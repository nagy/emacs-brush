//! Emacs dynamic module driving a persistent brush shell session.
//!
//! The Elisp package `brush.el` owns the public structs and wraps these
//! functions as `brush-session-start`, `brush-session-run` and
//! `brush-session-close`.  Each session holds one `brush_core::Shell` behind
//! an opaque user pointer, so variables, functions and the working directory
//! persist between executions.
//!
//! `#[defun(user_ptr)]` boxes the handle and installs an Emacs GC finalizer;
//! when the user pointer is collected, dropping the box closes the shell.

#![deny(unsafe_code)]

use std::{io::Write as _, sync::Arc};

use brush_builtins::BuiltinSet;
use brush_core::{
    ProfileLoadBehavior, RcLoadBehavior, Shell, SourceInfo,
    builtins::{
        Builtin, ContentOptions, ContentType, Invocation, ParseArgs, Registration, UsageError,
    },
    extensions::DefaultShellExtensions,
    openfiles::{OpenFile, OpenFiles},
};
use emacs::{Env, IntoLisp as _, Result, Value, defun};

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

struct ActiveSession {
    shell: Shell,
    runtime: tokio::runtime::Runtime,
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

async fn build_shell() -> std::result::Result<Shell, brush_core::Error> {
    let mut builtins =
        brush_builtins::default_builtins::<DefaultShellExtensions>(BuiltinSet::BashMode);
    for name in BLOCKED_BUILTINS {
        builtins.insert((*name).to_owned(), Registration::of::<BlockedBuiltin>());
    }
    Shell::builder()
        .builtins(builtins)
        .kill_external_commands_on_drop(true)
        .profile(ProfileLoadBehavior::Skip)
        .rc(RcLoadBehavior::Skip)
        .build()
        .await
}

async fn run_command(
    shell: &mut Shell,
    command: String,
) -> std::result::Result<(Vec<u8>, Vec<u8>, u8, bool), brush_core::Error> {
    // Regular files avoid the pipe EOF hang when a background job keeps a
    // descriptor open past the end of the foreground command.
    let stdout_file = tempfile::NamedTempFile::new()?;
    let stderr_file = tempfile::NamedTempFile::new()?;
    let mut params = shell.default_exec_params();
    params.set_fd(
        OpenFiles::STDOUT_FD,
        OpenFile::File(Arc::new(stdout_file.reopen()?)),
    );
    params.set_fd(
        OpenFiles::STDERR_FD,
        OpenFile::File(Arc::new(stderr_file.reopen()?)),
    );

    let result = shell
        .run_string(command, &SourceInfo::default(), &params)
        .await;
    drop(params);

    let stdout = std::fs::read(stdout_file.path())?;
    let stderr = std::fs::read(stderr_file.path())?;
    let result = result?;
    Ok((stdout, stderr, u8::from(result.exit_code), result.is_exit()))
}

/// Start a clean non-interactive shell session and return its handle.
#[defun(user_ptr)]
fn session_start() -> Result<SessionHandle> {
    let runtime = tokio::runtime::Builder::new_multi_thread()
        .worker_threads(1)
        .thread_name("brush-module")
        .enable_all()
        .build()
        .map_err(|err| emacs::Error::msg(format!("failed to start tokio runtime: {err}")))?;
    let shell = runtime
        .block_on(build_shell())
        .map_err(|err| emacs::Error::msg(format!("failed to start brush shell: {err}")))?;
    Ok(SessionHandle {
        session: Some(ActiveSession { shell, runtime }),
    })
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
        let ActiveSession { shell, runtime } = session
            .session
            .as_mut()
            .ok_or_else(|| emacs::Error::msg("brush session is closed"))?;
        runtime
            .block_on(run_command(shell, command))
            .map_err(|err| emacs::Error::msg(format!("brush execution failed: {err}")))?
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

/// Close SESSION's shell and release its native handle.
///
/// Called by `brush-session-close`; the GC finalizer drops the handle the
/// same way if the Elisp side is collected without an explicit close.
#[defun]
fn session_close(session: &mut SessionHandle) -> Result<()> {
    session.session = None;
    Ok(())
}
