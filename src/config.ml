open! Core
open! Async

module Caldav_upload_settings = struct
  type t =
    { server_url : string
    ; username : string option [@sexp.option]
    ; password : Gk_tools_helpers.Secret_source.t option [@sexp.option]
    }
  [@@deriving sexp, fields ~getters]
end

module Git_managed_sync_settings = struct
  module Repo = struct
    type t =
      { id : string
      ; dir : File_path.t
      }
    [@@deriving sexp]
  end

  type t = { repos : Repo.t list [@sexp.list] } [@@deriving sexp]
end

module Notmuch_git_settings = struct
  type t = { remote : string } [@@deriving sexp]
end

module Classify_mail_settings = struct
  module Destination = struct
    type t =
      { folder : File_path.Relative.t
      ; description : string
      }
    [@@deriving sexp]
  end

  type t =
    { destinations : Destination.t Nonempty_list.t
    ; system_prompt : String.Utf8.t option [@sexp.option]
    }
  [@@deriving sexp]
end

type t =
  { caldav_upload : Caldav_upload_settings.t option [@sexp.option]
  ; git_managed_sync : Git_managed_sync_settings.t option [@sexp.option]
  ; notmuch_git : Notmuch_git_settings.t option [@sexp.option]
  ; llm_completions : Gk_tools_helpers.Llm_completions.Settings.t option [@sexp.option]
  ; audio_transcriptions : Gk_tools_helpers.Audio_transcriptions.Settings.t option
       [@sexp.option]
  ; classify_mail : Classify_mail_settings.t option [@sexp.option]
  }
[@@deriving sexp, fields ~getters]

let empty =
  { caldav_upload = None
  ; git_managed_sync = None
  ; notmuch_git = None
  ; llm_completions = None
  ; audio_transcriptions = None
  ; classify_mail = None
  }
;;

let default_path () =
  let xdg = Xdg.create ~env:Sys.getenv () in
  File_path.of_string (Xdg.config_dir xdg ^/ "gk-tools.sexp")
;;

let load path =
  let path_string = File_path.to_string path in
  match%bind Sys.file_exists path_string with
  | `No | `Unknown -> Deferred.Or_error.return empty
  | `Yes -> Sexp_macro.load_sexp path_string [%of_sexp: t]
;;

let load_default () = load (default_path ())
