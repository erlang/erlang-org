# `ssh_sftpd`
[🔗](https://github.com/erlang/otp/blob/OTP-29.2.1/lib/ssh/src/ssh_sftpd.erl#L27)

Specifies the channel process to handle an SFTP subsystem.

Specifies a channel process to handle an SFTP subsystem.

# `subsystem_spec`

```erlang
-spec subsystem_spec(Options) -> Spec
                        when
                            Options ::
                                [{cwd, string()} |
                                 {file_handler, CbMod | {CbMod, FileState}} |
                                 {max_files, integer()} |
                                 {max_handles, integer()} |
                                 {max_path, integer()} |
                                 {root, string()} |
                                 {follow_symlinks_outside_root, boolean()} |
                                 {sftpd_vsn, integer()}],
                            Spec :: {Name, {CbMod, Options}},
                            Name :: string(),
                            CbMod :: atom(),
                            FileState :: term().
```

Is to be used together with `ssh:daemon/[1,2,3]`

The `Name` is `"sftp"` and `CbMod` is the name of the Erlang module implementing
the subsystem using the `m:ssh_server_channel` (replaces ssh_daemon_channel)
behaviour.

Options:

- **`cwd`** - Sets the initial current working directory for the server.

- **`file_handler`** - Determines which module to call for accessing the file
  server. The default value is `ssh_sftpd_file`, which uses the `m:file` and
  `m:filelib` APIs to access the standard OTP file server. This option can be
  used to plug in other file servers.

  When `root` is set, every path is resolved component by component with
  `read_link/2` of the file handler, to keep symbolic links within root.
  `read_link/2` must then return `{error, einval}` for a path that exists but
  is not a symbolic link, also if the file server has no symbolic links. Any
  other error fails the request.

- **`max_files`** - The default value is `0`, which means that there is no upper
  limit. If supplied, the number of filenames returned to the SFTP client per
  `READDIR` request is limited to at most the given value.

- **`max_handles`** - The default value is `1000`. Positive integer
  value represents the maximum number of file handles allowed for a
  connection.

  (Note: separate limitation might be also enforced by underlying
  operating system)

- **`max_path`** - The default value is `4096`. Positive integer value
    represents the maximum path length which cannot be exceeded in
    data provided by the SFTP client. (Note: limitations might be also
    enforced by underlying operating system)

- **`root`** - Sets the SFTP root directory. Must be an absolute path (e.g., `/tmp`).
  Then the user cannot see any files above this root. If, for example, the root
  directory is set to `/tmp`, then the user sees this directory as `/`. If the
  user then writes `cd /etc`, the user moves to `/tmp/etc`.

  Note: This provides application-level isolation. For additional security,
  consider using OS-level chroot or similar mechanisms. See the
  [SFTP subsystem](hardening.md#sftp-subsystem) section in the Hardening guide
  for deployment recommendations.

- **`follow_symlinks_outside_root`** - Only used together with `root`. The
  default value is `false`: a symlink inside the root that points outside it
  is not followed, and the operation fails as if the path did not exist. The
  option is temporary and will be removed in a future release.

  If set to `true`, such symlinks are followed. The client can then access the
  file or directory tree the symlink points to, including further symlinks in
  that tree. In a client supplied path, `..` never goes above the root. At the
  target of a symlink that leads out of the root, or out of the directory tree
  reached through such a symlink, `..` goes back to the directory holding the
  symlink; elsewhere it goes to the parent directory. A symlink to a file
  outside the root can only be the last component of a path.
  `SSH_FXP_REALPATH` returns the path as seen by the client, for example
  `/link/dir`. `SSH_FXP_READLINK` returns the target in the same form, or fails
  with `SSH_FX_PERMISSION_DENIED` if the client cannot see the target.

  Warning: with `true`, the root only protects files that no symlink leads to.
  Whoever can create, replace or move symlinks inside the root, or inside a
  directory tree a symlink points to, can give SFTP clients access to any file
  the OS process running the Erlang emulator can access. See
  [SFTP symlink risks](hardening.md#sftp-symlink-risks) in the Hardening guide.

- **`sftpd_vsn`** - Sets the SFTP version to use. Defaults to 5. Version 6 is
  under development and limited.

---

*Consult [api-reference.md](api-reference.md) for complete listing*
