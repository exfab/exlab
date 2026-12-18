(** Database operations for revocable Personal Access Tokens ([api_tokens]). *)

val create :
  user_id:int ->
  name:string ->
  token_prefix:string ->
  token_hash:string ->
  scopes:Exlab_core.Api_token.scope list ->
  expires_at:float option ->
  now:float ->
  (Exlab_core.Api_token.t, [> Caqti_error.t ]) result Lwt.t

val find_by_hash_with_role :
  string ->
  ( (Exlab_core.Api_token.t * Exlab_core.Types.user_role) option,
    [> Caqti_error.t ] )
  result
  Lwt.t

val list_by_user :
  int -> (Exlab_core.Api_token.t list, [> Caqti_error.t ]) result Lwt.t

val get_by_uid :
  string -> (Exlab_core.Api_token.t option, [> Caqti_error.t ]) result Lwt.t

val revoke : id:int -> now:float -> (unit, [> Caqti_error.t ]) result Lwt.t

val touch_last_used :
  id:int -> now:float -> (unit, [> Caqti_error.t ]) result Lwt.t
