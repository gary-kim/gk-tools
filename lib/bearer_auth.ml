open! Core
open! Async
open Deferred.Or_error.Let_syntax

type t = string option

let token_re = lazy (Re.compile Re.(whole_string (rep1 (rg '!' '~'))))

let resolve token =
  Option.value_map token ~default:(return None) ~f:(fun source ->
    let%bind token = Secret_source.resolve source in
    let token = String.strip token in
    let%map () =
      Result.ok_if_true
        (Re.execp (force token_re) token)
        ~error:
          (Error.of_string
             "Bearer token must be nonempty printable ASCII and contain no whitespace")
      |> Deferred.return
    in
    Some token)
;;

let headers t =
  Option.map t ~f:(fun token -> "Authorization", [%string "Bearer %{token}"])
  |> Option.to_list
;;

let redact t =
  Option.value_map t ~default:Fn.id ~f:(fun token ->
    String.substr_replace_all ~pattern:token ~with_:"[REDACTED]")
;;

let redact_error t error =
  let text = Error.to_string_hum error in
  let redacted = redact t text in
  if String.equal text redacted then error else Error.of_string redacted
;;
