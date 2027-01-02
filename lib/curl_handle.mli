open! Core
open! Async

val with_handle : (Curl.t -> 'a Deferred.Or_error.t) -> 'a Deferred.Or_error.t
