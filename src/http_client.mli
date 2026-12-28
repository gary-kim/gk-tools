open! Core
open! Async

module Method : sig
  type t =
    | Get
    | Head
    | Post of string
    | Put of string
end

val basic_auth_header : username:string -> password:string -> string * string

val request
  :  meth:Method.t
  -> headers:(string * string) list
  -> timeout:Time_ns.Span.t
  -> Uri.t
  -> string Deferred.Or_error.t
