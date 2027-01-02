open! Core
open! Async

type t

module Uid : sig
  type t [@@deriving sexp_of]
end

module Mailbox : sig
  type t [@@deriving equal]

  val of_folder : delimiter:char -> Mail_folder.t -> t Or_error.t
end

val with_mailbox
  :  server:Host_and_port.t
  -> username:string
  -> password:string
  -> mailbox:Mailbox.t
  -> f:(t -> 'a Deferred.Or_error.t)
  -> 'a Deferred.Or_error.t

val newest : t -> limit:int -> Uid.t list Deferred.Or_error.t
val fetch : t -> Uid.t -> string Deferred.Or_error.t
val move : t -> Uid.t -> destination:Mailbox.t -> unit Deferred.Or_error.t

module For_testing : sig
  val parse_fetch : uid:int -> string -> string Or_error.t
end
