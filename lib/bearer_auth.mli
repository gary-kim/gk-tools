open! Core
open! Async

type t

val resolve : Secret_source.t option -> t Deferred.Or_error.t
val headers : t -> (string * string) list
val redact : t -> string -> string
val redact_error : t -> Error.t -> Error.t
