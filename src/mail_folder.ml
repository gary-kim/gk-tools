open! Core

include
  (val String_id.make
         ~caller_identity:
           (Bin_prot.Shape.Uuid.of_string "f026bf26-1602-4bcc-b4d6-0fd35b36c457")
         ~module_name:"Mail_folder"
         ~include_default_validation:true
         ())
