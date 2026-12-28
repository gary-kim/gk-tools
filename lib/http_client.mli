open! Core
open! Async

module Form_part : sig
  type t =
    | Field of string * string
    | File of
        { name : string
        ; filename : string
        ; content_type : string
        ; data : string
        }
end

module Method : sig
  type t =
    | Get
    | Head
    | Post of string
    | Post_multipart of Form_part.t Nonempty_list.t
    | Put of string
end

val basic_auth_header : username:string -> password:string -> string * string

val request
  :  ?redact:(string -> string)
  -> meth:Method.t
  -> headers:(string * string) list
  -> timeout:Time_ns.Span.t
  -> Uri.t
  -> string Deferred.Or_error.t
