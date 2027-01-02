open! Core
open! Async

module Settings : sig
  module Reasoning_effort : sig
    type t =
      | None
      | Low
      | Medium
      | High
      | Xhigh
    [@@deriving sexp, string]
  end

  module Reasoning_summary : sig
    type t =
      | Auto
      | Concise
      | Detailed
    [@@deriving sexp, string]
  end

  module Max_output_tokens : sig
    type t [@@deriving sexp]

    val raw : t -> int
  end

  module Temperature : sig
    type t [@@deriving sexp]

    val raw : t -> float
  end

  type t =
    { url : Model_endpoint.Url.t
    ; token : Secret_source.t option
    ; model : Model_endpoint.Model.t
    ; system_prompt : String.Utf8.t option
    ; reasoning_effort : Reasoning_effort.t option
    ; reasoning_summary : Reasoning_summary.t option
    ; max_output_tokens : Max_output_tokens.t option
    ; temperature : Temperature.t option
    ; timeout : Model_endpoint.Timeout.t
    }
  [@@deriving sexp]
end

module Message : sig
  module Role : sig
    type t =
      | User
      | Assistant
      | System
      | Developer
    [@@deriving sexp]
  end

  type t =
    { role : Role.t
    ; content : String.Utf8.t
    }
end

module Tool : sig
  module Content : sig
    type t

    val text : String.Utf8.t -> t
    val image : mime_type:Mcp.Protocol.Mime_type.t -> data:string -> t
    val file : filename:string -> mime_type:Mcp.Protocol.Mime_type.t -> data:string -> t
  end

  type t

  val create
    :  name:string
    -> description:string
    -> properties:Mcp.Protocol.Schema.t Mcp.Protocol.Json_object.t
    -> of_jsonaf:(Jsonaf.t -> 'a)
    -> f:('a -> Content.t Nonempty_list.t Deferred.Or_error.t)
    -> t
end

module Response : sig
  type t =
    { content : String.Utf8.t
    ; reasoning : String.Utf8.t list
    }
  [@@deriving sexp_of]
end

type t

val create : Settings.t -> t Deferred.Or_error.t

module History : sig
  type t

  val empty : t
end

val complete_with_history
  :  t
  -> history:History.t
  -> ?session_id:Uuid.t
  -> ?instructions:String.Utf8.t
  -> ?tools:Tool.t Nonempty_list.t
  -> ?max_tool_rounds:int
  -> Message.t Nonempty_list.t
  -> (Response.t * History.t) Deferred.Or_error.t

val complete
  :  t
  -> ?session_id:Uuid.t
  -> ?instructions:String.Utf8.t
  -> ?tools:Tool.t Nonempty_list.t
  -> ?max_tool_rounds:int
  -> Message.t Nonempty_list.t
  -> Response.t Deferred.Or_error.t
