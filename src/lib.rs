//! Emacs dynamic module driving a persistent brush shell session.
//!
//! The Elisp package `brush.el` owns the public structs and wraps these
//! functions as `brush-session-start`, `brush-session-run`,
//! `brush-session-run-async` and `brush-session-close`.  Each session holds
//! one `brush_core::Shell` behind an opaque user pointer, so variables,
//! functions and the working directory persist between executions.
//!
//! `#[defun(user_ptr)]` boxes the handle and installs an Emacs GC finalizer;
//! when the user pointer is collected, dropping the box closes the shell.

#![deny(unsafe_code)]

use std::{
    io::{Read as _, Write as _},
    path::PathBuf,
    sync::{Arc, Mutex},
};

use brush_builtins::BuiltinSet;
use brush_core::{
    ProfileLoadBehavior, RcLoadBehavior, Shell, SourceInfo,
    builtins::{
        Builtin, ContentOptions, ContentType, Invocation, ParseArgs, Registration, UsageError,
    },
    extensions::{
        DefaultErrorFormatter, DefaultProcessLauncher, DefaultTaskSpawner, ProcessLauncher,
        ShellExtensionsImpl,
    },
    openfiles::{OpenFile, OpenFiles},
    processes::{ChildProcess, LaunchRequest, ProcessGroup},
};
use emacs::{Env, IntoLisp as _, Result, Value, defun};
use tokio::{net::unix::pipe as unix_pipe, sync::oneshot};

#[derive(Clone, Default)]
struct ProcessGroupLauncher {
    groups: Arc<Mutex<Vec<i32>>>,
}

impl ProcessGroupLauncher {
    const fn new(groups: Arc<Mutex<Vec<i32>>>) -> Self {
        Self { groups }
    }
}

impl ProcessLauncher for ProcessGroupLauncher {
    fn spawn(&self, mut request: LaunchRequest) -> std::io::Result<ChildProcess> {
        if matches!(request.process_group, ProcessGroup::Inherit) {
            request.process_group = ProcessGroup::New {
                take_foreground: false,
            };
        }
        let child = DefaultProcessLauncher.spawn(request)?;
        if let Some(pgid) = child.pgid()
            && let Ok(mut groups) = self.groups.lock()
            && !groups.contains(&pgid)
        {
            groups.push(pgid);
        }
        Ok(child)
    }

    fn exec(&self, request: LaunchRequest) -> std::io::Error {
        DefaultProcessLauncher.exec(request)
    }
}

type BrushExtensions =
    ShellExtensionsImpl<DefaultErrorFormatter, ProcessGroupLauncher, DefaultTaskSpawner>;
type BrushShell = Shell<BrushExtensions>;

fn clear_groups(groups: &Arc<Mutex<Vec<i32>>>) {
    if let Ok(mut groups) = groups.lock() {
        groups.clear();
    }
}

#[cfg(unix)]
fn kill_groups(groups: &Arc<Mutex<Vec<i32>>>) {
    if let Ok(mut groups) = groups.lock() {
        for pgid in groups.drain(..) {
            if pgid > 0 {
                let _ = nix::sys::signal::killpg(
                    nix::unistd::Pid::from_raw(pgid),
                    nix::sys::signal::Signal::SIGKILL,
                );
            }
        }
    }
}

#[cfg(not(unix))]
fn kill_groups(groups: &Arc<Mutex<Vec<i32>>>) {
    clear_groups(groups);
}

/// Let Tokio initialize its signal listeners, then restore Emacs's handlers.
///
/// Tokio installs process-wide handlers through `signal-hook-registry`.
/// Inside Emacs, Emacs's SIGCHLD handler and that handler chain into each
/// other through `lib_child_handler` until the stack overflows. Tokio skips
/// installation once a signal is initialized, so restoring Emacs's action
/// leaves Emacs as the only handler installed.
#[cfg(unix)]
#[allow(
    unsafe_code,
    reason = "sigaction is needed to inspect and restore Emacs's exact signal actions"
)]
fn restore_emacs_signal_handlers(runtime: &tokio::runtime::Runtime) -> std::io::Result<()> {
    use std::ptr;

    use nix::libc;

    let _guard = runtime.enter();
    for signal in [libc::SIGINT, libc::SIGTSTP, libc::SIGCHLD] {
        let mut old = std::mem::MaybeUninit::<libc::sigaction>::uninit();
        // SAFETY: sigaction writes the current action into the provided pointer.
        if unsafe { libc::sigaction(signal, ptr::null(), old.as_mut_ptr()) } != 0 {
            return Err(std::io::Error::last_os_error());
        }
        // SAFETY: sigaction returned success and initialized `old`.
        let old = unsafe { old.assume_init() };
        let registered =
            tokio::signal::unix::signal(tokio::signal::unix::SignalKind::from_raw(signal));
        // SAFETY: `old` is the action returned by sigaction for this signal.
        let restore_result = unsafe { libc::sigaction(signal, &raw const old, ptr::null_mut()) };
        drop(registered?);
        if restore_result != 0 {
            return Err(std::io::Error::last_os_error());
        }
    }
    Ok(())
}

emacs::plugin_is_GPL_compatible!();

#[emacs::module(name = "brush-core", defun_prefix = "brush-core", mod_in_name = false)]
#[allow(
    clippy::missing_const_for_fn,
    clippy::unnecessary_wraps,
    reason = "the module macro requires an `fn(&Env) -> Result<()>` initializer"
)]
fn init(_: &Env) -> Result<()> {
    Ok(())
}

type CommandOutput = (Vec<u8>, Vec<u8>, u8, bool);
type Notifier = Arc<Mutex<Option<Box<dyn std::io::Write + Send + Sync>>>>;
const NOTIFY_BYTE: &[u8] = b"1";
const OUTPUT_READ_CHUNK: usize = 8192;
const OUTPUT_DRAIN_LIMIT: usize = 64;

#[derive(Clone, Copy)]
enum OutputStream {
    Stdout,
    Stderr,
}

#[derive(Default)]
struct OutputQueue {
    events: Vec<(OutputStream, Vec<u8>)>,
    notified: bool,
}

struct OutputSink {
    queue: Arc<Mutex<OutputQueue>>,
    notifier: Notifier,
}

impl Clone for OutputSink {
    fn clone(&self) -> Self {
        Self {
            queue: Arc::clone(&self.queue),
            notifier: Arc::clone(&self.notifier),
        }
    }
}

fn notify(notifier: &Notifier) {
    if let Ok(mut slot) = notifier.lock()
        && let Some(writer) = slot.as_mut()
    {
        let _ = writer.write_all(NOTIFY_BYTE);
        let _ = writer.flush();
    }
}

fn publish_output(sink: &OutputSink, stream: OutputStream, chunk: &[u8]) {
    let should_notify = match sink.queue.lock() {
        Ok(mut queue) => {
            queue.events.push((stream, chunk.to_vec()));
            if queue.notified {
                false
            } else {
                queue.notified = true;
                true
            }
        }
        Err(_) => return,
    };
    if should_notify {
        notify(&sink.notifier);
    }
}

enum DrainOutcome {
    Eof,
    Drained,
    Error,
}

fn drain_output(
    reader: &unix_pipe::Receiver,
    stream: OutputStream,
    sink: Option<&OutputSink>,
    bytes: &mut Vec<u8>,
) -> DrainOutcome {
    let mut buffer = [0_u8; OUTPUT_READ_CHUNK];
    for _ in 0..OUTPUT_DRAIN_LIMIT {
        match reader.try_read(&mut buffer) {
            Ok(0) => return DrainOutcome::Eof,
            Ok(count) => {
                bytes.extend_from_slice(&buffer[..count]);
                if let Some(sink) = sink {
                    publish_output(sink, stream, &buffer[..count]);
                }
            }
            Err(err) if err.kind() == std::io::ErrorKind::Interrupted => {}
            Err(err) if err.kind() == std::io::ErrorKind::WouldBlock => {
                return DrainOutcome::Drained;
            }
            Err(_) => return DrainOutcome::Error,
        }
    }
    DrainOutcome::Drained
}

async fn read_pipe(
    reader: unix_pipe::Receiver,
    stream: OutputStream,
    sink: Option<OutputSink>,
    mut stop: oneshot::Receiver<()>,
) -> Vec<u8> {
    let mut bytes = Vec::new();
    loop {
        match drain_output(&reader, stream, sink.as_ref(), &mut bytes) {
            DrainOutcome::Eof | DrainOutcome::Error => return bytes,
            DrainOutcome::Drained => {}
        }
        tokio::select! {
            biased;
            _ = &mut stop => {
                let Ok(fd) = reader.into_nonblocking_fd() else {
                    return bytes;
                };
                let mut file = std::fs::File::from(fd);
                let mut buffer = [0_u8; OUTPUT_READ_CHUNK];
                let mut drained = 0;
                while drained < OUTPUT_DRAIN_LIMIT {
                    match file.read(&mut buffer) {
                        Ok(0) => return bytes,
                        Ok(count) => {
                            bytes.extend_from_slice(&buffer[..count]);
                            if let Some(sink) = sink.as_ref() {
                                publish_output(sink, stream, &buffer[..count]);
                            }
                            drained += 1;
                        }
                        Err(err) if err.kind() == std::io::ErrorKind::Interrupted => {}
                        Err(err) if err.kind() == std::io::ErrorKind::WouldBlock => break,
                        Err(_) => return bytes,
                    }
                }
                return bytes;
            }
            ready = reader.readable() => {
                if ready.is_err() {
                    return bytes;
                }
            }
        }
    }
}

struct AsyncJob {
    cancel: Option<oneshot::Sender<()>>,
    outcome: Arc<Mutex<Option<JobOutcome>>>,
}

enum JobOutcome {
    Done {
        shell: BrushShell,
        result: std::result::Result<CommandOutput, String>,
    },
    Cancelled {
        shell: BrushShell,
    },
}

struct ActiveSession {
    shell: Option<BrushShell>,
    runtime: tokio::runtime::Runtime,
    job: Option<AsyncJob>,
    groups: Arc<Mutex<Vec<i32>>>,
    notifier: Notifier,
    output: Arc<Mutex<OutputQueue>>,
}

struct SessionHandle {
    session: Option<ActiveSession>,
}

/// Builtins whose operations address the host Emacs process instead of the
/// shell's own state.  They stay registered as stubs so that a bare name does
/// not fall through to an external program either.
const BLOCKED_BUILTINS: &[&str] = &["bg", "exec", "fg", "kill", "suspend", "ulimit", "umask"];

struct BlockedBuiltin;

impl ParseArgs for BlockedBuiltin {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> std::result::Result<String, brush_core::Error> {
        Ok(format!("{name}: unavailable in an embedded shell\n"))
    }

    fn parse(_invocation: Invocation<'_>) -> std::result::Result<Self, UsageError> {
        Ok(Self)
    }
}

impl<SE: brush_core::ShellExtensions> Builtin<SE> for BlockedBuiltin {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: brush_core::ExecutionContext<'_, SE>,
    ) -> impl std::future::Future<
        Output = std::result::Result<brush_core::ExecutionResult, Self::Error>,
    > + Send {
        let name = context.command_name.clone();
        let result = writeln!(context.stderr(), "{name}: unavailable in an embedded shell")
            .map(|()| brush_core::ExecutionResult::general_error())
            .map_err(Into::into);
        std::future::ready(result)
    }
}

async fn build_shell(
    directory: Option<PathBuf>,
) -> std::result::Result<(BrushShell, Arc<Mutex<Vec<i32>>>), brush_core::Error> {
    let groups = Arc::new(Mutex::new(Vec::new()));
    let launcher = ProcessGroupLauncher::new(Arc::clone(&groups));
    let mut builtins = brush_builtins::default_builtins::<BrushExtensions>(BuiltinSet::BashMode);
    for name in BLOCKED_BUILTINS {
        builtins.insert((*name).to_owned(), Registration::of::<BlockedBuiltin>());
    }
    let working_dir = directory.map_or_else(std::env::current_dir, Ok)?;
    let shell = Shell::builder_with_extensions::<BrushExtensions>()
        .builtins(builtins)
        .process_launcher(launcher)
        .kill_external_commands_on_drop(true)
        .profile(ProfileLoadBehavior::Skip)
        .rc(RcLoadBehavior::Skip)
        .working_dir(working_dir)
        .build()
        .await?;
    Ok((shell, groups))
}

struct CommandPipes {
    params: brush_core::ExecutionParameters,
    stdout_stop: oneshot::Sender<()>,
    stderr_stop: oneshot::Sender<()>,
    stdout_task: tokio::task::JoinHandle<Vec<u8>>,
    stderr_task: tokio::task::JoinHandle<Vec<u8>>,
}

impl CommandPipes {
    fn new(
        shell: &BrushShell,
        sink: Option<OutputSink>,
    ) -> std::result::Result<Self, brush_core::Error> {
        let (stdout_tx, stdout_rx) = unix_pipe::pipe()?;
        let (stderr_tx, stderr_rx) = unix_pipe::pipe()?;
        let stdout_file = std::fs::File::from(stdout_tx.into_blocking_fd()?);
        let stderr_file = std::fs::File::from(stderr_tx.into_blocking_fd()?);
        let mut params = shell.default_exec_params();
        params.set_fd(OpenFiles::STDOUT_FD, OpenFile::File(Arc::new(stdout_file)));
        params.set_fd(OpenFiles::STDERR_FD, OpenFile::File(Arc::new(stderr_file)));
        let (stdout_stop, stdout_stop_rx) = oneshot::channel();
        let (stderr_stop, stderr_stop_rx) = oneshot::channel();
        let stdout_task = tokio::spawn(read_pipe(
            stdout_rx,
            OutputStream::Stdout,
            sink.clone(),
            stdout_stop_rx,
        ));
        let stderr_task = tokio::spawn(read_pipe(
            stderr_rx,
            OutputStream::Stderr,
            sink,
            stderr_stop_rx,
        ));
        Ok(Self {
            params,
            stdout_stop,
            stderr_stop,
            stdout_task,
            stderr_task,
        })
    }

    async fn finish(self) -> (Vec<u8>, Vec<u8>) {
        let _ = self.stdout_stop.send(());
        let _ = self.stderr_stop.send(());
        let stdout = self.stdout_task.await.unwrap_or_default();
        let stderr = self.stderr_task.await.unwrap_or_default();
        (stdout, stderr)
    }
}

async fn run_command(
    shell: &mut BrushShell,
    command: String,
) -> std::result::Result<CommandOutput, brush_core::Error> {
    let pipes = CommandPipes::new(shell, None)?;
    let source = SourceInfo::default();
    let result = {
        let future = shell.run_string(command, &source, &pipes.params);
        future.await
    };
    let (stdout, stderr) = pipes.finish().await;
    let result = result?;
    Ok((stdout, stderr, u8::from(result.exit_code), result.is_exit()))
}

async fn run_job(
    mut shell: BrushShell,
    command: String,
    cancel: oneshot::Receiver<()>,
    outcome: Arc<Mutex<Option<JobOutcome>>>,
    groups: Arc<Mutex<Vec<i32>>>,
    notifier: Notifier,
    output: Arc<Mutex<OutputQueue>>,
) {
    enum RunResult {
        Finished(std::result::Result<CommandOutput, String>),
        Cancelled,
    }

    let sink = OutputSink {
        queue: output,
        notifier: Arc::clone(&notifier),
    };
    let result = match CommandPipes::new(&shell, Some(sink)) {
        Err(err) => RunResult::Finished(Err(format!("brush execution failed: {err}"))),
        Ok(pipes) => {
            let source = SourceInfo::default();
            let shell_outcome = {
                let future = shell.run_string(command, &source, &pipes.params);
                tokio::pin!(future);
                tokio::select! {
                    result = &mut future => Some(result),
                    _ = cancel => None,
                }
            };
            let (stdout, stderr) = pipes.finish().await;
            match shell_outcome {
                Some(Ok(result)) => RunResult::Finished(Ok((
                    stdout,
                    stderr,
                    u8::from(result.exit_code),
                    result.is_exit(),
                ))),
                Some(Err(err)) => {
                    RunResult::Finished(Err(format!("brush execution failed: {err}")))
                }
                None => RunResult::Cancelled,
            }
        }
    };
    let outcome_value = match result {
        RunResult::Finished(result) => {
            clear_groups(&groups);
            JobOutcome::Done { shell, result }
        }
        RunResult::Cancelled => {
            kill_groups(&groups);
            JobOutcome::Cancelled { shell }
        }
    };
    if let Ok(mut slot) = outcome.lock() {
        *slot = Some(outcome_value);
    }
    notify(&notifier);
}

fn start_session(directory: Option<String>) -> Result<SessionHandle> {
    let runtime = tokio::runtime::Builder::new_multi_thread()
        .worker_threads(2)
        .thread_name("brush-module")
        .enable_all()
        .build()
        .map_err(|err| emacs::Error::msg(format!("failed to start tokio runtime: {err}")))?;
    #[cfg(unix)]
    restore_emacs_signal_handlers(&runtime).map_err(|err| {
        emacs::Error::msg(format!("failed to restore Emacs signal handlers: {err}"))
    })?;
    let (shell, groups) = runtime
        .block_on(build_shell(directory.map(PathBuf::from)))
        .map_err(|err| emacs::Error::msg(format!("failed to start brush shell: {err}")))?;
    Ok(SessionHandle {
        session: Some(ActiveSession {
            shell: Some(shell),
            runtime,
            job: None,
            groups,
            notifier: Arc::new(Mutex::new(None)),
            output: Arc::new(Mutex::new(OutputQueue::default())),
        }),
    })
}

/// Start a clean non-interactive shell session and return its handle.
#[defun(user_ptr)]
fn session_start() -> Result<SessionHandle> {
    start_session(None)
}

/// Start a clean non-interactive shell session in DIRECTORY and return its handle.
///
/// When DIRECTORY is nil, the shell starts in the process working directory.
#[defun(user_ptr)]
fn session_start_in(directory: Option<String>) -> Result<SessionHandle> {
    start_session(directory)
}

/// Run shell source COMMAND in SESSION and return (STDOUT STDERR STATUS EXITED).
///
/// STDOUT and STDERR are unibyte strings; STATUS is the exit code 0 to 255;
/// EXITED is non-nil when the command exited the shell.
#[defun]
fn session_run<'e>(
    env: &'e Env,
    session: &mut SessionHandle,
    command: String,
) -> Result<Value<'e>> {
    let (stdout, stderr, status, exited) = {
        let active = session
            .session
            .as_mut()
            .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
        if active.job.is_some() {
            return Err(emacs::Error::msg("brush session is busy"));
        }
        if let Ok(mut queue) = active.output.lock() {
            queue.events.clear();
            queue.notified = false;
        }
        let ActiveSession {
            shell: shell_slot,
            runtime,
            job: _,
            groups,
            notifier: _,
            output: _,
        } = active;
        let shell = shell_slot
            .as_mut()
            .ok_or_else(|| emacs::Error::msg("brush session is busy"))?;
        clear_groups(groups);
        let result = runtime
            .block_on(run_command(shell, command))
            .map_err(|err| emacs::Error::msg(format!("brush execution failed: {err}")))?;
        if result.3 {
            *shell_slot = None;
        }
        clear_groups(groups);
        result
    };
    if exited {
        session.session = None;
    }
    let values = vec![
        stdout.into_lisp(env)?,
        stderr.into_lisp(env)?,
        i64::from(status).into_lisp(env)?,
        exited.into_lisp(env)?,
    ];
    env.list(&values)
}

/// Set PROCESS as SESSION's completion notification pipe.
///
/// Replaces any previous pipe, including the one a running job will use.
/// PROCESS must be an Emacs pipe process.  When an async run finishes, the
/// worker writes one byte to it so its filter can collect the answer.
#[defun]
fn session_set_notifier<'e>(
    env: &'e Env,
    session: &mut SessionHandle,
    process: Value<'e>,
) -> Result<()> {
    let active = session
        .session
        .as_mut()
        .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
    let writer = env.open_channel(process)?;
    let mut slot = active
        .notifier
        .lock()
        .map_err(|_| emacs::Error::msg("brush notifier lock is poisoned"))?;
    *slot = Some(Box::new(writer));
    Ok(())
}

/// Start running COMMAND on SESSION's worker runtime and return nil.
///
/// Use `session_poll` to collect the answer, and `session_cancel` to
/// interrupt the run.  A session runs one command at a time.
#[defun]
fn session_run_async(session: &mut SessionHandle, command: String) -> Result<()> {
    let active = session
        .session
        .as_mut()
        .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
    if active.job.is_some() {
        return Err(emacs::Error::msg("brush session is busy"));
    }
    let shell = active
        .shell
        .take()
        .ok_or_else(|| emacs::Error::msg("brush session is busy"))?;
    let groups = Arc::clone(&active.groups);
    let notifier = Arc::clone(&active.notifier);
    let output = Arc::clone(&active.output);
    if let Ok(mut queue) = output.lock() {
        queue.events.clear();
        queue.notified = false;
    }
    clear_groups(&groups);
    let outcome = Arc::new(Mutex::new(None));
    let task_outcome = Arc::clone(&outcome);
    let (cancel, cancel_rx) = oneshot::channel();
    active.runtime.spawn(run_job(
        shell,
        command,
        cancel_rx,
        task_outcome,
        groups,
        notifier,
        output,
    ));
    active.job = Some(AsyncJob {
        cancel: Some(cancel),
        outcome,
    });
    Ok(())
}

/// Collect the answer of an async run on SESSION, or nil while it runs.
///
/// The answer is the list (STDOUT STDERR STATUS EXITED) on completion,
/// or the symbol `cancelled` when the run was interrupted.
#[defun]
fn session_poll<'e>(env: &'e Env, session: &mut SessionHandle) -> Result<Value<'e>> {
    let outcome = {
        let active = session
            .session
            .as_mut()
            .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
        let job = active
            .job
            .as_ref()
            .ok_or_else(|| emacs::Error::msg("no async brush execution is running"))?;
        let taken = job
            .outcome
            .lock()
            .map_err(|_| emacs::Error::msg("brush async outcome lock is poisoned"))?
            .take();
        match taken {
            Some(outcome) => outcome,
            None => return ().into_lisp(env),
        }
    };
    match outcome {
        JobOutcome::Cancelled { shell } => {
            if let Some(active) = session.session.as_mut() {
                active.shell = Some(shell);
                active.job = None;
            }
            Ok(env.intern("cancelled")?)
        }
        JobOutcome::Done { shell, result } => {
            let exited = result.as_ref().is_ok_and(|(_, _, _, exited)| *exited);
            if let Some(active) = session.session.as_mut() {
                if exited {
                    active.shell = None;
                } else {
                    active.shell = Some(shell);
                }
                active.job = None;
            }
            if exited {
                session.session = None;
            }
            let (stdout, stderr, status, _) = result.map_err(emacs::Error::msg)?;
            let values = vec![
                stdout.into_lisp(env)?,
                stderr.into_lisp(env)?,
                i64::from(status).into_lisp(env)?,
                exited.into_lisp(env)?,
            ];
            env.list(&values)
        }
    }
}

/// Return and clear SESSION's pending output chunks.
///
/// Each chunk is a list (STREAM BYTES), where STREAM is `stdout` or
/// `stderr` and BYTES is a unibyte string.
#[defun]
fn session_take_output<'e>(env: &'e Env, session: &mut SessionHandle) -> Result<Value<'e>> {
    let events = {
        let active = session
            .session
            .as_mut()
            .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
        let mut queue = active
            .output
            .lock()
            .map_err(|_| emacs::Error::msg("brush output lock is poisoned"))?;
        queue.notified = false;
        std::mem::take(&mut queue.events)
    };
    let mut pairs = Vec::with_capacity(events.len());
    for (stream, bytes) in events {
        let symbol = match stream {
            OutputStream::Stdout => "stdout",
            OutputStream::Stderr => "stderr",
        };
        let stream_value = env.intern(symbol)?;
        let bytes_value = bytes.into_lisp(env)?;
        pairs.push(env.list([stream_value, bytes_value])?);
    }
    env.list(&pairs)
}

/// Ask SESSION's running async execution to cancel.
///
/// Return non-nil when a running execution received the request, and
/// nil when the session has no async execution to cancel.
#[defun]
fn session_cancel(session: &mut SessionHandle) -> Result<bool> {
    let active = session
        .session
        .as_mut()
        .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
    let Some(job) = active.job.as_mut() else {
        return Ok(false);
    };
    let Some(cancel) = job.cancel.take() else {
        return Ok(false);
    };
    Ok(cancel.send(()).is_ok())
}

/// Return SESSION's current working directory.
#[defun]
fn session_cwd(session: &mut SessionHandle) -> Result<String> {
    let active = session
        .session
        .as_ref()
        .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
    let shell = active
        .shell
        .as_ref()
        .ok_or_else(|| emacs::Error::msg("brush session is busy"))?;
    Ok(shell.working_dir().to_string_lossy().into_owned())
}

/// Change SESSION's working directory to DIRECTORY and return the new directory.
#[defun]
fn session_set_cwd(session: &mut SessionHandle, directory: String) -> Result<String> {
    let active = session
        .session
        .as_mut()
        .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
    let shell = active
        .shell
        .as_mut()
        .ok_or_else(|| emacs::Error::msg("brush session is busy"))?;
    shell
        .set_working_dir(directory)
        .map_err(|err| emacs::Error::msg(format!("failed to set working directory: {err}")))?;
    Ok(shell.working_dir().to_string_lossy().into_owned())
}

/// Close SESSION's shell and release its native handle.
///
/// Called by `brush-session-close`; the GC finalizer drops the handle the
/// same way if the Elisp side is collected without an explicit close.
#[defun]
fn session_close(session: &mut SessionHandle) -> Result<()> {
    if let Some(active) = session.session.as_mut() {
        if let Ok(mut slot) = active.notifier.lock() {
            slot.take();
        }
        if let Some(job) = active.job.as_mut()
            && let Some(cancel) = job.cancel.take()
        {
            let _ = cancel.send(());
        }
        kill_groups(&active.groups);
    }
    session.session = None;
    Ok(())
}
