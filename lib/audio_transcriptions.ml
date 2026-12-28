open! Core
open! Async
open Deferred.Or_error.Let_syntax

module Settings = struct
  type t =
    { url : Model_endpoint.Url.t
    ; token : Secret_source.t option [@sexp.option]
    ; model : Model_endpoint.Model.t
    ; timeout : Model_endpoint.Timeout.t [@default Model_endpoint.default_timeout]
    }
  [@@deriving sexp]
end

module Format = struct
  type t =
    | Wav
    | Flac
    | Mp3
    | Mp4
    | M4a
    | Ogg
    | Webm
  [@@deriving sexp, string ~capitalize:"snake_case"]

  let mime_type = function
    | Wav -> "audio/wav"
    | Flac -> "audio/flac"
    | Mp3 -> "audio/mpeg"
    | Mp4 | M4a -> "audio/mp4"
    | Ogg -> "audio/ogg"
    | Webm -> "audio/webm"
  ;;
end

module Response = struct
  module Utf8 = struct
    include String.Utf8
    include functor Jsonaf.Jsonafable.Of_stringable
  end

  open Jsonaf.Export

  module Language = struct
    type t = { code : string }
    [@@deriving of_jsonaf, sexp_of] [@@jsonaf.allow_extra_fields]
  end

  module Logprob = struct
    type t =
      { token : Utf8.t option [@default None]
      ; bytes : int list option [@default None]
      ; logprob : float option [@default None]
      }
    [@@deriving of_jsonaf, sexp_of] [@@jsonaf.allow_extra_fields]
  end

  module Usage = struct
    module Input_token_details = struct
      type t =
        { audio_tokens : int option [@default None]
        ; text_tokens : int option [@default None]
        }
      [@@deriving of_jsonaf, sexp_of] [@@jsonaf.allow_extra_fields]
    end

    module Tokens = struct
      type t =
        { input_tokens : int
        ; output_tokens : int
        ; total_tokens : int
        ; input_token_details : Input_token_details.t option [@default None]
        }
      [@@deriving of_jsonaf, sexp_of] [@@jsonaf.allow_extra_fields]
    end

    module Duration = struct
      type t = { seconds : float }
      [@@deriving of_jsonaf, sexp_of] [@@jsonaf.allow_extra_fields]
    end

    type t =
      | Tokens of Tokens.t
      | Duration of Duration.t
    [@@deriving of_jsonaf ~capitalize:"snake_case", sexp_of]

    let t_of_jsonaf = Tagged_object.of_jsonaf t_of_jsonaf
  end

  type t =
    { text : Utf8.t
    ; languages : Language.t list option [@default None]
    ; logprobs : Logprob.t list option [@default None]
    ; usage : Usage.t option [@default None]
    }
  [@@deriving of_jsonaf, sexp_of] [@@jsonaf.allow_extra_fields]
end

type t =
  { url : Uri.t
  ; auth : Bearer_auth.t
  ; model : string
  ; timeout : Time_ns.Span.t
  }

let create (settings : Settings.t) =
  let%map auth =
    Bearer_auth.resolve settings.token
    |> Deferred.Or_error.tag ~tag:"audio_transcriptions token"
  in
  { url = Model_endpoint.Url.to_uri settings.url
  ; auth
  ; model = Model_endpoint.Model.to_string settings.model
  ; timeout = Model_endpoint.Timeout.raw settings.timeout
  }
;;

let transcribe t ?prompt ~format audio =
  let parts : Http_client.Form_part.t Nonempty_list.t =
    let file : Http_client.Form_part.t =
      File
        { name = "file"
        ; filename = [%string "audio.%{format#Format}"]
        ; content_type = Format.mime_type format
        ; data = audio
        }
    in
    Field ("model", t.model)
    :: Option.value_map prompt ~default:[ file ] ~f:(fun prompt ->
      [ Field ("prompt", String.Utf8.to_string prompt); file ])
  in
  let result =
    let%bind body =
      Http_client.request
        ~redact:(Bearer_auth.redact t.auth)
        ~meth:(Post_multipart parts)
        ~headers:(Bearer_auth.headers t.auth)
        ~timeout:t.timeout
        t.url
      |> Deferred.Or_error.tag ~tag:"audio transcription request"
    in
    Jsonaf.parse body
    |> Or_error.bind ~f:(fun json ->
      Or_error.try_with (fun () -> Response.t_of_jsonaf json))
    |> Or_error.tag ~tag:"invalid audio transcription response"
    |> Deferred.return
  in
  Deferred.Result.map_error result ~f:(Bearer_auth.redact_error t.auth)
;;
