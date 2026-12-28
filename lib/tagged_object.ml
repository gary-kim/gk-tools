open! Core
open Jsonaf.Export

module Tag = struct
  type t = { type_ : string [@key "type"] }
  [@@deriving of_jsonaf] [@@jsonaf.allow_extra_fields]
end

let of_jsonaf convert json =
  let { Tag.type_ } = Tag.t_of_jsonaf json in
  convert (`Array [ `String type_; json ])
;;
