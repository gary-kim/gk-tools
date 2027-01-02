open! Core
open! Async
open Deferred.Or_error.Let_syntax

module Uid = struct
  module T = Validated.Make_bin_io_compare_hash_sexp (struct
      include Int

      let here = [%here]
      let validate = Int.validate_bound ~min:(Incl 1) ~max:(Incl 0xffff_ffff)
      let validate_binio_deserialization = true
    end)

  include T
  include Comparable.Make_plain (T)

  let parse text =
    Int.of_string_opt text
    |> Or_error.of_option_lazy_sexp
         ~error:[%lazy_message "Invalid IMAP UID" (text : string)]
    |> Or_error.bind ~f:create
  ;;
end

let max_message_bytes = 64 * 1024 * 1024

(* libcurl rejects response lines over 64 KiB. *)
let max_search_messages = 5000

type t =
  { curl : Curl.t
  ; exists : int
  }

let escape =
  lazy (String.Escaping.escape ~escapeworthy:[ '"' ] ~escape_char:'\\' |> unstage)
;;

let validate field value =
  if String.is_empty value || not (String.for_all value ~f:Char.is_print)
  then Or_error.error_s [%message "Expected nonempty printable ASCII" (field : string)]
  else Ok value
;;

module Mailbox = struct
  type t = string [@@deriving equal, sexp_of]

  (* TODO: Support non-ASCII folders *)
  let of_folder ~delimiter folder =
    let%map.Or_error name =
      Mail_folder.to_string folder
      |> String.substr_replace_all ~pattern:"&" ~with_:"&-"
      |> String.tr ~target:'/' ~replacement:delimiter
      |> validate "mailbox"
      |> Or_error.tag_s_lazy
           ~tag:[%lazy_message "Unsupported folder" (folder : Mail_folder.t)]
    in
    Bool.select (String.Caseless.equal name "INBOX") "INBOX" name
  ;;

  let quote t = [%string {|"%{force escape t}"|}]
end

module Request = struct
  type t =
    | Noop
    | Search of
        { low : int
        ; high : int
        }
    | Fetch of Uid.t
    | Move of Uid.t * Mailbox.t
  [@@deriving sexp_of]

  let encode = function
    | Noop -> "NOOP"
    | Search { low; high } -> [%string "UID SEARCH %{low#Int}:%{high#Int} UNDELETED"]
    | Fetch uid -> [%string "UID FETCH %{Uid.raw uid#Int} (UID BODY.PEEK[])"]
    | Move (uid, mailbox) ->
      [%string "UID MOVE %{Uid.raw uid#Int} %{Mailbox.quote mailbox}"]
  ;;
end

module Response = struct
  type t =
    { headers : string
    ; body : string
    }
end

let append buffer chunk =
  Buffer.add_string buffer chunk;
  String.length chunk
;;

let command curl request =
  [%log.debug "IMAP request" (request : Request.t)];
  let timeout =
    match (request : Request.t) with
    | Fetch _ -> 600
    | Noop | Search _ | Move _ -> 30
  in
  let headers = Buffer.create 256
  and body = Buffer.create 4096 in
  Curl.set_timeout curl timeout;
  Curl.set_ftpresponsetimeout curl timeout;
  Curl.set_customrequest curl (Request.encode request |> Curl.escape);
  Curl.set_headerfunction curl (append headers);
  Curl.set_writefunction curl (append body);
  let%map () =
    Curl_async.Expert.perform (Curl_async.t ()) curl
    |> Deferred.Or_error.tag_s_lazy
         ~tag:
           (lazy
             (let reply = Buffer.contents headers |> String.split_lines |> List.last in
              [%message
                "IMAP request failed"
                  (request : Request.t)
                  (reply : (string option[@sexp.option]))]))
  in
  { Response.headers = Buffer.contents headers; body = Buffer.contents body }
;;

let search t ~low ~high =
  let%bind { body; _ } = command t.curl (Search { low; high }) in
  String.split_lines body
  |> List.filter_map ~f:(fun line ->
    match String.split (String.uppercase line) ~on:' ' with
    | "*" :: "SEARCH" :: uids -> Some uids
    | _ -> None)
  |> Nonempty_list.of_list
  |> Or_error.of_option ~error:(Error.of_string "Expected an IMAP SEARCH result")
  |> Or_error.bind ~f:(fun results ->
    Nonempty_list.to_list results
    |> List.concat
    |> List.filter ~f:(Fn.non String.is_empty)
    |> List.map ~f:Uid.parse
    |> Or_error.combine_errors)
  |> Or_error.map ~f:Uid.Set.of_list
  |> Deferred.return
;;

let newest t ~limit =
  let%map uids =
    Deferred.Or_error.repeat_until_finished (t.exists, Uid.Set.empty) (fun (high, uids) ->
      if high < 1 || Set.length uids >= limit
      then return (`Finished uids)
      else (
        let low = Int.max 1 (high - max_search_messages + 1) in
        let%map older = search t ~low ~high in
        `Repeat (low - 1, Set.union older uids)))
  in
  Set.to_sequence uids ~order:`Decreasing |> Sequence.split_n _ limit |> fst
;;

let fetch_line =
  lazy
    (Re.compile
       Re.(
         seq
           [ bol
           ; str "* "
           ; rep1 digit
           ; no_case (str " FETCH (")
           ; rep notnl
           ; no_case (str "UID ")
           ; group (rep1 digit)
           ; char ' '
           ; rep notnl
           ; no_case (str "BODY[] {")
           ; group (rep1 digit)
           ; str "}\r\n"
           ]))
;;

let parse_fetch ~uid body =
  let%bind.Or_error line =
    Re.exec_opt (force fetch_line) body
    |> Or_error.of_option
         ~error:
           (Error.of_string "Expected an IMAP FETCH response with a UID and a message")
  in
  let message = String.drop_prefix body (Re.Group.stop line 0) in
  let found = Re.Group.get_opt line 1
  and expected = Re.Group.get_opt line 2
  and received = String.length message in
  let%map.Or_error () =
    Result.ok_if_true
      ([%equal: string option] found (Some (Int.to_string (Uid.raw uid))))
      ~error:
        (Error.create_s
           [%message "Wrong IMAP message" (uid : Uid.t) (found : string option)])
  and () =
    Result.ok_if_true
      ([%equal: string option] expected (Some (Int.to_string received)))
      ~error:
        (Error.create_s
           [%message
             "Incomplete IMAP message" (expected : string option) (received : int)])
  in
  message
;;

let fetch t uid =
  let attempt () =
    let%bind { body; _ } = command t.curl (Fetch uid) in
    parse_fetch ~uid body |> Deferred.return
  in
  match%bind.Deferred attempt () with
  | Ok message -> return message
  | Error error ->
    [%log.warn "retrying IMAP FETCH" (uid : Uid.t) (error : Error.t)];
    attempt ()
    |> Deferred.Or_error.tag_s_lazy ~tag:[%lazy_message "IMAP FETCH" (uid : Uid.t)]
;;

let move t uid ~destination =
  command t.curl (Move (uid, destination)) |> Deferred.Or_error.ignore_m
;;

let uidvalidity response =
  String.split_lines response
  |> List.find_map ~f:(fun line ->
    let%bind.Option rest =
      String.chop_prefix (String.uppercase line) ~prefix:"* OK [UIDVALIDITY "
    in
    let%bind.Option value, _ = String.lsplit2 rest ~on:']' in
    Result.ok (Uid.parse value))
  |> Or_error.of_option ~error:(Error.of_string "Missing IMAP UIDVALIDITY")
;;

let exists response =
  String.split_lines response
  |> List.find_map ~f:(fun line ->
    match String.split (String.uppercase line) ~on:' ' with
    | [ "*"; count; "EXISTS" ] -> Int.of_string_opt count
    | _ -> None)
  |> Or_error.of_option ~error:(Error.of_string "Missing IMAP EXISTS")
;;

let server_url ({ host; port } as server : Host_and_port.t) =
  let%map.Or_error () =
    Result.ok_if_true
      ((not (String.is_empty host)) && Int.between port ~low:1 ~high:65535)
      ~error:(Error.create_s [%message "Invalid IMAP server" (server : Host_and_port.t)])
  in
  Uri.make ~scheme:"imaps" ~host ~port ~path:"/" () |> Uri.to_string
;;

let with_mailbox ~server ~username ~password ~mailbox ~f =
  let%bind url = server_url server |> Deferred.return
  and username = validate "username" username |> Deferred.return
  and password = validate "password" password |> Deferred.return in
  let mailbox_url = [%string "%{url}%{Curl.escape mailbox}"] in
  Gk_tools_helpers.Curl_handle.with_handle (fun curl ->
    Curl.set_url curl mailbox_url;
    Curl.set_lowspeedlimit curl 1;
    Curl.set_lowspeedtime curl 30;
    Curl.set_maxfilesizelarge curl (Int64.of_int max_message_bytes);
    Curl.set_username curl username;
    Curl.set_password curl password;
    let%bind { headers; _ } = command curl Noop in
    let%bind validity = uidvalidity headers |> Deferred.return
    and exists = exists headers |> Deferred.return in
    Curl.set_url curl [%string "%{mailbox_url};UIDVALIDITY=%{Uid.raw validity#Int}"];
    f { curl; exists })
;;

module For_testing = struct
  let parse_fetch ~uid body =
    let%bind.Or_error uid = Uid.create uid in
    parse_fetch ~uid body
  ;;
end
