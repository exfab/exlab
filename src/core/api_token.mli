(** Pure domain types and logic for Personal Access Tokens ([exlab_pat_...]). *)

type scope = Read | Read_write [@@deriving show, eq]

val string_of_scope : scope -> string
val scope_of_string : string -> (scope, string) result
val yojson_of_scope : scope -> Yojson.Safe.t
val scope_of_yojson : Yojson.Safe.t -> scope

type t = {
  id : int;
  uid : string;
  user_id : int;
  name : string;
  token_prefix : string;
  token_hash : string;
  scopes : scope list;
  expires_at : float option; [@yojson.option]
  last_used_at : float option; [@yojson.option]
  revoked_at : float option; [@yojson.option]
  created_at : float;
}
[@@deriving yojson, show, eq]

val token_prefix_tag : string
val default_expires_in_days : int
val max_expires_in_days : int

val hash_token : string -> string
(** Returns the lowercase hex-encoded SHA-256 digest of a raw token string. *)

val generate : random_bytes:string -> (string * string * string, string) result
(** [generate ~random_bytes] builds [(plaintext, token_prefix, token_hash)] from
    32 cryptographic random bytes. *)

val parse_bearer_header :
  string option -> [ `Missing | `Bearer of string | `Malformed ]
(** Parses an HTTP [Authorization] header value. *)

val validate_create :
  name:string ->
  scopes:string list option ->
  expires_in_days:int option ->
  now:float ->
  (string * scope list * float option, string) result
(** Validates token creation parameters, applying defaults ([["read"]] scope and
    90-day expiry). *)

val is_active :
  now:float -> revoked_at:float option -> expires_at:float option -> bool
(** Returns [true] iff the token has not been revoked and has not expired. *)

val allows_http_method : scope list -> string -> bool
(** Returns [true] iff the token scopes authorize the given HTTP method. *)
