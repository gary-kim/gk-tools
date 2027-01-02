open! Core

let command =
  Command.group
    ~summary:"Miscellaneous commands"
    [ "classify-mail", Classify_mail.command
    ; "classify-mail-imap", Classify_mail.imap_command
    ; ( "claude"
      , Command.group
          ~summary:"Claude-related helper commands"
          [ "statusline", Claude_statusline.command ] )
    ; "framework-keyboard-remap", Framework_keyboard.command
    ]
;;
