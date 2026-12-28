open! Core

module Url : sig
  type t [@@deriving sexp]

  val to_uri : t -> Uri.t
end

module Model : sig
  type t [@@deriving sexp, to_string]
end

module Timeout : sig
  type t [@@deriving sexp]

  val raw : t -> Time_ns.Span.t
end

val default_timeout : Timeout.t
