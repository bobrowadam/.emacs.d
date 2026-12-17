# Fix commands failing only from some buffers

`process-file: Setting current directory` means the buffer's default-directory is gone, often
a removed worktree in a long-lived buffer. git -C doesn't help. List buffers whose
default-directory fails file-directory-p, reproduce with with-current-buffer, and fix the
helper by binding default-directory to the target root. Workaround: reset the stale buffer's
directory. Read *Messages*; a minibuffer-quit backtrace is just C-g under debug-on-quit.
