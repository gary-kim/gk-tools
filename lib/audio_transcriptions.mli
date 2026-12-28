open! Core
open! Async

module Settings : sig
  type t =
    { url : Model_endpoint.Url.t
    ; token : Secret_source.t option
    ; model : Model_endpoint.Model.t
    ; timeout : Model_endpoint.Timeout.t
    }
  [@@deriving sexp]
end

module Format : sig
  type t =
    | Wav
    | Flac
    | Mp3
    | Mp4
    | M4a
    | Ogg
    | Webm
  [@@deriving sexp]
end

module Response : sig
  module Language : sig
    type t = { code : string } [@@deriving sexp_of]
  end

  module Logprob : sig
    type t =
      { token : String.Utf8.t option
      ; bytes : int list option
      ; logprob : float option
      }
    [@@deriving sexp_of]
  end

  module Usage : sig
    module Input_token_details : sig
      type t =
        { audio_tokens : int option
        ; text_tokens : int option
        }
      [@@deriving sexp_of]
    end

    module Tokens : sig
      type t =
        { input_tokens : int
        ; output_tokens : int
        ; total_tokens : int
        ; input_token_details : Input_token_details.t option
        }
      [@@deriving sexp_of]
    end

    module Duration : sig
      type t = { seconds : float } [@@deriving sexp_of]
    end

    type t =
      | Tokens of Tokens.t
      | Duration of Duration.t
    [@@deriving sexp_of]
  end

  type t =
    { text : String.Utf8.t
    ; languages : Language.t list option
    ; logprobs : Logprob.t list option
    ; usage : Usage.t option
    }
  [@@deriving sexp_of]
end

type t

val create : Settings.t -> t Deferred.Or_error.t

(** Implements OpenAI's
    {{:https://developers.openai.com/api/reference/resources/audio/subresources/transcriptions/methods/create}
      Create transcription}
    endpoint. *)
val transcribe
  :  t
  -> ?prompt:String.Utf8.t
  -> format:Format.t
  -> string
  -> Response.t Deferred.Or_error.t
