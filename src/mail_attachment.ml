open! Core
open! Async
open Deferred.Or_error.Let_syntax
open Jsonaf.Export

module Notmuch_part = struct
  module Content = struct
    module Message = struct
      type 'a t = { body : 'a list } [@@deriving of_jsonaf] [@@jsonaf.allow_extra_fields]
    end

    type 'a t =
      | Text of string
      | Parts of 'a list
      | Messages of 'a Message.t list
    [@@deriving of_jsonaf]

    let t_of_jsonaf part_of_jsonaf json =
      let tag =
        match json with
        | `String _ -> "Text"
        | `Array (first :: _) when Option.is_some (Jsonaf.member "body" first) ->
          "Messages"
        | _ -> "Parts"
      in
      t_of_jsonaf part_of_jsonaf (`Array [ `String tag; json ])
    ;;
  end

  type t =
    { id : int
    ; filename : string option [@default None]
    ; content_type : string [@key "content-type"]
    ; content_disposition : string option [@key "content-disposition"] [@default None]
    ; content : t Content.t option [@default None]
    }
  [@@deriving of_jsonaf] [@@jsonaf.allow_extra_fields]

  let collect root =
    Sequence.unfold ~init:[ root ] ~f:(fun pending ->
      match pending with
      | [] -> None
      | part :: pending ->
        let children =
          match part.content with
          | None | Some (Text _) -> []
          | Some (Parts parts) -> parts
          | Some (Messages messages) ->
            List.concat_map messages ~f:(fun message -> message.body)
        in
        Some (part, children @ pending))
    |> Sequence.filter ~f:(fun part ->
      Option.is_some part.filename
      || Option.exists part.content_disposition ~f:(String.Caseless.equal "attachment"))
  ;;

  let filename t =
    Option.value_or_thunk t.filename ~default:(fun () ->
      let extension =
        Bool.select (String.Caseless.equal t.content_type "application/pdf") ".pdf" ""
      in
      [%string "attachment-%{t.id#Int}%{extension}"])
  ;;
end

module Kind = struct
  type t =
    | Text
    | Image of Mcp.Protocol.Mime_type.t
    | Pdf of Mcp.Protocol.Mime_type.t

  let of_content_type content_type =
    match String.lowercase content_type with
    | ("image/png" | "image/jpeg" | "image/webp" | "image/gif") as mime_type ->
      let%map.Or_error mime_type = Mcp.Protocol.Mime_type.of_string mime_type in
      Image mime_type
    | "application/pdf" as mime_type ->
      let%map.Or_error mime_type = Mcp.Protocol.Mime_type.of_string mime_type in
      Pdf mime_type
    | mime_type when String.is_prefix mime_type ~prefix:"text/" -> Ok Text
    (* TODO: Add fallback for unrecognized mime types *)
    | mime_type ->
      Or_error.error_s
        [%message "unsupported attachment content type" (mime_type : string)]
  ;;
end

module Description = struct
  type t =
    { part_id : int
    ; filename : string
    ; content_type : string
    }
  [@@deriving jsonaf_of]
end

type t =
  { description : Description.t
  ; read : Kind.t -> string Deferred.Or_error.t
  }

module Arguments = struct
  type t = { part_id : int option } [@@deriving of_jsonaf]

  let properties =
    let part_id =
      Mcp.Protocol.Schema.any_of
        [ Mcp.Protocol.Schema.create Integer; Mcp.Protocol.Schema.create Null ]
    in
    String.Map.singleton "part_id" part_id
  ;;
end

let max_attachment_bytes = 1_000_000

let validate_size data =
  let bytes = String.length data in
  let%map.Or_error () =
    Result.ok_if_true
      (bytes <= max_attachment_bytes)
      ~error:
        (Error.create_s
           [%message "attachment is too large" (bytes : int) (max_attachment_bytes : int)])
  in
  data
;;

let listing parts =
  Gk_tools_helpers.Llm_completions.Tool.Content.text
    (List.map parts ~f:(fun part -> part.description)
     |> [%jsonaf_of: Description.t list]
     |> Jsonaf.to_string
     |> String.Utf8.sanitize)
;;

let content { description = { content_type; filename; _ }; read } =
  let%bind kind = Kind.of_content_type content_type |> Deferred.return in
  let%bind data = read kind in
  let%map data = validate_size data |> Deferred.return in
  match kind with
  | Text -> Gk_tools_helpers.Llm_completions.Tool.Content.text (String.Utf8.sanitize data)
  | Image mime_type ->
    Gk_tools_helpers.Llm_completions.Tool.Content.image ~mime_type ~data
  | Pdf mime_type ->
    Gk_tools_helpers.Llm_completions.Tool.Content.file ~filename ~mime_type ~data
;;

let tool fetch_parts =
  let parts = Lazy_deferred.create_or_error fetch_parts in
  Gk_tools_helpers.Llm_completions.Tool.create
    ~name:"get_email_attachment"
    ~description:
      "Read attachments from the email being classified. Call with part_id=null to list \
       attachments and their part IDs, then call with a part ID to read one. Supports \
       text, PDF, PNG, JPEG, WebP, and GIF attachments up to 1 MB."
    ~properties:Arguments.properties
    ~of_jsonaf:[%of_jsonaf: Arguments.t]
    ~f:(fun { Arguments.part_id } ->
      let%bind parts = Lazy_deferred.force parts in
      let%map content =
        match part_id with
        | None -> return (listing parts)
        | Some part_id ->
          let%bind part =
            List.find parts ~f:(fun part -> Int.equal part.description.part_id part_id)
            |> Or_error.of_option_lazy_sexp
                 ~error:[%lazy_message "no attachment with this part ID" (part_id : int)]
            |> Deferred.return
          in
          content part
      in
      Nonempty_list.singleton content)
;;

let of_notmuch ~message_id =
  let query = Notmuch_query.of_message_id message_id in
  let attachment (part : Notmuch_part.t) =
    let read (kind : Kind.t) =
      match kind with
      | Text ->
        (match part.content with
         | Some (Text text) -> return text
         | None | Some (Parts _ | Messages _) ->
           Deferred.Or_error.error_string "notmuch returned no attachment text")
      | Image _ | Pdf _ ->
        Gk_tools_helpers.Logged_process.run
          ~prog:"notmuch"
          ~args:
            [ "show"
            ; "--format=raw"
            ; [%string "--part=%{part.id#Int}"]
            ; "--decrypt=false"
            ; query
            ]
          ()
    in
    let filename = Notmuch_part.filename part in
    { description = { part_id = part.id; filename; content_type = part.content_type }
    ; read
    }
  in
  tool (fun () ->
    let%bind body =
      Gk_tools_helpers.Logged_process.run
        ~prog:"notmuch"
        ~args:
          [ "show"
          ; "--format=json"
          ; "--format-version=5"
          ; "--part=1"
          ; "--include-html"
          ; "--decrypt=false"
          ; query
          ]
        ()
    in
    let%map root =
      Or_error.try_with (fun () -> Jsonaf.of_string body |> [%of_jsonaf: Notmuch_part.t])
      |> Deferred.return
    in
    Notmuch_part.collect root |> Sequence.map ~f:attachment |> Sequence.to_list)
;;

let content_type headers =
  let media_type =
    Email_message_kernel.Private.Media_type.from_headers headers
    |> Option.value_or_thunk ~default:(fun () ->
      Email_message_kernel.Private.Media_type.default ())
  in
  let mime_type = Email_message_kernel.Private.Media_type.mime_type media_type in
  let subtype = Email_message_kernel.Private.Media_type.mime_subtype media_type in
  [%string "%{mime_type}/%{subtype}"]
;;

let unnamed = "unnamed-attachment"

(* [all_attachments] ignores the filename in an inline [Content-Disposition]. *)
let overlooked_attachments email =
  Sequence.unfold_step
    ~init:[ None, email ]
    ~f:(fun pending ->
      match pending with
      | [] -> Done
      | (container_headers, email) :: pending ->
        (match Email_message_kernel.Content.parse ?container_headers email with
         | Ok (Multipart { parts; container_headers; _ }) ->
           let parts = List.map parts ~f:(fun part -> Some container_headers, part) in
           Skip { state = parts @ pending }
         | Ok (Message message) -> Skip { state = (None, message) :: pending }
         | Ok (Data _) -> Yield { value = email; state = pending }
         | Error _ -> Skip { state = pending }))
  |> Sequence.filter ~f:(fun email ->
    let content = Email_message_kernel.Simple.Content.of_email email in
    match
      ( Email_message_kernel.Simple.Content.content_disposition content
      , Email_message_kernel.Simple.Content.attachment_name content )
    with
    | `Inline, None -> true
    | _ -> false)
  |> Sequence.to_list
  |> List.concat_map ~f:(fun email ->
    Email_message_kernel.modify_headers email ~f:(fun headers ->
      let parameters =
        Email_message_kernel.Headers.last headers "Content-Disposition"
        |> Option.bind ~f:(String.lsplit2 ~on:';')
        |> Option.value_map ~default:"" ~f:snd
      in
      Email_message_kernel.Headers.set
        headers
        ~name:"Content-Disposition"
        ~value:[%string "attachment;%{parameters}"])
    |> Email_message.Email.Simple.all_attachments)
  |> List.filter ~f:(fun part ->
    (not (String.equal (Email_message.Email.Simple.Attachment.filename part) unnamed))
    || String.equal
         (Email_message.Email.Simple.Attachment.headers part |> content_type)
         "application/pdf")
;;

let of_email email =
  let attachment index part =
    let content_type =
      Email_message.Email.Simple.Attachment.headers part |> content_type
    in
    let filename = Email_message.Email.Simple.Attachment.decoded_filename part in
    let filename =
      if String.equal content_type "application/pdf" && String.equal filename unnamed
      then "document.pdf"
      else String.Utf8.sanitize filename |> String.Utf8.to_string
    in
    let read _ =
      Email_message.Email.Simple.Attachment.raw_data part
      |> Or_error.map ~f:Email_message_kernel.Bigstring_shared.to_string
      |> Deferred.return
    in
    { description = { part_id = index + 1; filename; content_type }; read }
  in
  match
    Email_message.Email.Simple.all_attachments ~include_inline_parts:`Named email
    @ overlooked_attachments email
  with
  | [] -> None
  | parts -> Some (tool (fun () -> List.mapi parts ~f:attachment |> return))
;;
