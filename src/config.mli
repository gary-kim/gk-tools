open! Core
open! Async

module Caldav_upload_settings : sig
  type t =
    { server_url : string
    ; username : string option
    ; password : Gk_tools_helpers.Secret_source.t option
    }
  [@@deriving sexp, fields ~getters]
end

module Git_managed_sync_settings : sig
  module Repo : sig
    type t =
      { id : string
      ; dir : File_path.t
      }
    [@@deriving sexp]
  end

  type t = { repos : Repo.t list } [@@deriving sexp]
end

module Notmuch_git_settings : sig
  type t = { remote : string } [@@deriving sexp]
end

module Classify_mail_settings : sig
  module Destination : sig
    type t =
      { folder : File_path.Relative.t
      ; description : string
      }
    [@@deriving sexp]
  end

  type t =
    { destinations : Destination.t Nonempty_list.t
    ; system_prompt : String.Utf8.t option
    }
  [@@deriving sexp]
end

type t

val empty : t
val caldav_upload : t -> Caldav_upload_settings.t option
val git_managed_sync : t -> Git_managed_sync_settings.t option
val notmuch_git : t -> Notmuch_git_settings.t option
val llm_completions : t -> Gk_tools_helpers.Llm_completions.Settings.t option
val audio_transcriptions : t -> Gk_tools_helpers.Audio_transcriptions.Settings.t option
val classify_mail : t -> Classify_mail_settings.t option
val default_path : unit -> File_path.t
val load : File_path.t -> t Deferred.Or_error.t
val load_default : unit -> t Deferred.Or_error.t
