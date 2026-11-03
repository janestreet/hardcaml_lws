(** Internal module for shared utilities between runtime implementations *)

open Hardcaml

val create_scope_from_shared_config : flatten_design:bool -> Lws.Config.t -> Scope.t
