use super::*;

pub(crate) mod fs_errors;
pub(crate) mod fs_ops;
pub(crate) mod fs_syscalls;
mod helpers;
mod io_cathandle;
mod io_handle;
mod io_handle_open;
pub(crate) mod io_handle_readiness;
mod io_handle_read;
mod io_handle_state;
mod io_handle_write;
mod io_notification;
mod io_path_lexical;
mod io_path_mutate;
mod io_path_read;
mod io_path_stat;
mod io_pipe;
mod io_pipe_read;
pub(crate) mod io_spec_kind;
pub(crate) mod io_spec_lexical;
mod io_spec_paths;
mod io_spec_split;
mod native_io_path;
mod path_spec;
mod user_spec;
pub(crate) mod rakudo_filetest;
mod resolve;

// Only `lock` on a system with `fcntl` names its error attributes.
#[cfg(unix)]
pub(crate) use helpers::io_exception_failure_with;
pub(crate) use helpers::{
    IoPathExtensionPartsSpec, closing_read_limit, io_exception_failure,
    io_file_test, io_path_missing_failure,
    numeric_limit_arg, path_is_executable, path_is_readable, path_is_writable,
};
