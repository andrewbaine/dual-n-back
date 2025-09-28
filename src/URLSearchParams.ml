
type t

external make: string -> t = "URLSearchParams" [@@mel.new]
external get: t -> string -> string option = "get"   [@@mel.send] [@@mel.return nullable]

external toString: t -> string = "toString" [@@mel.send]
external set: t -> name:string -> value:string -> unit = "set" [@@mel.send]
external append: t -> name:string -> value:string -> unit = "append" [@@mel.send]
external getAll: t -> string -> string array = "getAll" [@@mel.send]

