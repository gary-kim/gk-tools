open! Core

val of_notmuch : message_id:string -> Gk_tools_helpers.Llm_completions.Tool.t
val of_email : Email_message_kernel.t -> Gk_tools_helpers.Llm_completions.Tool.t option
