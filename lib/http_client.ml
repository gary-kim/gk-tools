open! Core
open! Async
open Deferred.Or_error.Let_syntax

module Form_part = struct
  type t =
    | Field of string * string
    | File of
        { name : string
        ; filename : string
        ; content_type : string
        ; data : (string[@sexp.opaque])
        }
  [@@deriving sexp_of]

  let to_curl t : Curl.curlMIMEPart =
    let name, filename, headers, data =
      match t with
      | Field (name, value) -> name, None, [], value
      | File { name; filename; content_type; data } ->
        name, Some filename, [ [%string "Content-Type: %{content_type}"] ], data
    in
    { encoding = CURLMIME_NONE
    ; headers
    ; subparts = []
    ; data = CURLMIME_DATA_WITH_NAME { data = String data; name = Some name; filename }
    }
  ;;
end

module Method = struct
  type t =
    | Get
    | Head
    | Post of string
    | Post_multipart of Form_part.t Nonempty_list.t
    | Put of string
  [@@deriving sexp_of]

  let configure t curl =
    let set_body body =
      Curl.set_postfieldsize curl (String.length body);
      Curl.set_postfields curl body
    in
    match t with
    | Get -> Curl.set_httpget curl true
    | Head -> Curl.set_nobody curl true
    | Post body -> set_body body
    | Post_multipart parts ->
      Nonempty_list.map parts ~f:Form_part.to_curl
      |> Nonempty_list.to_list
      |> Curl.set_mimepost curl
    | Put body ->
      set_body body;
      Curl.set_customrequest curl "PUT"
  ;;
end

let validate_url url =
  match Uri.scheme url, Uri.host url with
  | Some ("http" | "https"), Some host when not (String.is_empty host) -> Ok url
  | scheme, host ->
    Or_error.error_s
      [%message
        "URL must use http or https and have a host"
          (scheme : string option)
          (host : string option)]
;;

let basic_auth_header ~username ~password =
  let credentials = Base64.encode_string [%string "%{username}:%{password}"] in
  "Authorization", [%string "Basic %{credentials}"]
;;

let add_url_credentials headers url =
  match Uri.user url, Uri.password url with
  | Some username, Some password
    when not (List.Assoc.mem headers "Authorization" ~equal:String.Caseless.equal) ->
    basic_auth_header ~username ~password :: headers
  | _ -> headers
;;

let user_agent = lazy [%string "libcurl/%{(Curl.version_info ()).version}"]
let disable_expect_continue = "Expect:"
let disable_proxy curl = Curl.set_proxy curl ""

(* libcurl resends a request, even a POST, if a reused connection turns out to be dead. *)
let disable_connection_reuse curl =
  Curl.set_freshconnect curl true;
  Curl.set_forbidreuse curl true
;;

let configure curl ~meth ~url ~headers ~timeout =
  Curl.set_nosignal curl true;
  Curl.set_url curl (Uri.with_userinfo url None |> Uri.to_string);
  Method.configure meth curl;
  Curl.set_useragent curl (force user_agent);
  Curl.set_httpheader
    curl
    (disable_expect_continue
     :: List.map (add_url_credentials headers url) ~f:(fun (name, value) ->
       [%string "%{name}: %{value}"]));
  Curl.set_connecttimeout curl 10;
  Curl.set_timeoutms curl (Int.max 1 (Time_ns.Span.to_int_ms timeout));
  disable_proxy curl;
  disable_connection_reuse curl
;;

let request ?(redact = Fn.id) ~meth ~headers ~timeout url =
  [%log.debug
    "HTTP request"
      (meth : Method.t)
      ~url:(Uri.to_string url : string)
      (headers : (string * string) list)];
  let%bind url = validate_url url |> Deferred.return in
  let%bind { http_code = status_code; headers; body } =
    Deferred.Or_error.try_with_join ~extract_exn:true (fun () ->
      force Curl_async.global_init;
      let curl = Curl.init () in
      Monitor.protect
        ~finally:(fun () ->
          Curl.cleanup curl;
          Deferred.unit)
        (fun () ->
          configure curl ~meth ~url ~headers ~timeout;
          Curl_async.Http.perform (Curl_async.t ()) curl Response))
  in
  let body = Bigstring.to_string body in
  [%log.debug
    "HTTP response" (status_code : int) (headers : (string * string) list) (body : string)];
  if Curl_async.Http.http_code_is_success status_code
  then return body
  else
    Deferred.Or_error.error_s
      [%message
        "HTTP request failed"
          (status_code : int)
          ~body:(String.prefix (redact body) 2048 : string)]
;;
