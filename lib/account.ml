(* Forge accounts: which login a repository is read as (spec: forge accounts). *)

let valid_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' -> true
  | _ -> false

(* A GitHub login: alphanumerics, hyphens and (enterprise-managed logins) underscores,
   at most 39 characters, never starting with a hyphen (it is passed to [gh] as a flag
   value). *)
let valid s =
  let n = String.length s in
  n >= 1 && n <= 39 && s.[0] <> '-' && s.[0] <> '_' && String.for_all valid_char s

(* A credential pasted where a login belongs is refused whatever its shape: the token
   prefixes ([ghp_], [gho_], [ghu_], [ghs_], [ghr_]) are not logins, and the redaction
   patterns (which hold for longer values) apply as well. *)
let looks_like_token s =
  Redact.contains_secret s
  || String.length s >= 4
     && s.[0] = 'g'
     && s.[1] = 'h'
     && String.contains "pousr" s.[2]
     && s.[3] = '_'

let check s =
  if valid s && not (looks_like_token s) then Ok s
  else
    (* The value is not echoed: it may be a credential pasted by mistake. *)
    Error
      "invalid account login (expected a GitHub login: letters, digits, '-' or '_', at \
       most 39 characters, not starting with '-' or '_'; a token is not a login)"

let token_argv account = [| "gh"; "auth"; "token"; "--user"; account |]

(* An empty value removes the variable from the child's environment ({!Proc.run}).
   [gh auth token] returns GH_TOKEN verbatim when it is set, whatever [--user] says. *)
let token_env =
  [
    ("GH_TOKEN", "");
    ("GITHUB_TOKEN", "");
    ("GH_ENTERPRISE_TOKEN", "");
    ("GITHUB_ENTERPRISE_TOKEN", "");
  ]
