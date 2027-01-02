open! Core

type t [@@deriving equal, sexp, string]

val arg_type : t Command.Arg_type.t
