(** Forge accounts: the login a repository or source is read as (spec: forge accounts).

    An account is only a login name. The token is obtained at run time with
    [gh auth token --user <login>] ({!token_argv}), kept in memory for one refresh
    ({!Repo_refresh.limiter}) and given to the one [gh] process that needs it, through its
    environment ([GH_TOKEN]). It is never written to disk, the database, a log, a gap or
    any tool output, and a failure to obtain it is the gap "no token for account <login>"
    ({!Proc.failure}), never a fallback to another account. GitLab accounts are not
    supported: [glab] holds one token per host. *)

val valid : string -> bool
(** [valid s] is [true] for a GitHub login: 1 to 39 letters, digits, ['-'] or ['_'], not
    starting with ['-'] or ['_']. *)

val check : string -> (string, string) result
(** [check s] is [Ok s] when {!valid}, else a message naming the rule. *)

val token_argv : string -> string array
(** [token_argv login] is [gh auth token --user login]. [login] must be {!valid}. *)

val token_env : (string * string) list
(** Environment overrides for the token command itself: [GH_TOKEN], [GITHUB_TOKEN],
    [GH_ENTERPRISE_TOKEN] and [GITHUB_ENTERPRISE_TOKEN] removed ({!Proc.run}: an empty
    value unsets), so that an ambient token cannot answer in place of the account's. *)
