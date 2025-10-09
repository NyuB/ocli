type position =
  { row : int
  ; col : int
  }

(** Terminal events
    - [Size position] -> signals that the surrouding window has been resized to [position.row] x [position.col] *)
type ansi_event =
  | Up
  | Right
  | Down
  | Left
  | Del
  | Suppr
  | Enter
  | Esc
  | Size of position
  | Unknown
  | Char of char

val string_of_ansi_event : ansi_event -> string
val events_of_bytes : char list -> ansi_event list

(** Ansi sequence to clear the screen. Moves cursor to the top left of the screen *)
val clear_screen : char list

val show_cursor : char list
val hide_cursor : char list
val save_cursor : char list
val restore_cursor : char list

(** Ansi sequence to move to the given position *)
val move : position -> string

(** Ansi sequence to ask the terminal for it's current dimensions *)
val ask_dimensions : char list

type color =
  | Black
  | White
  | Red
  | Green
  | Blue
  | Yellow
  | Magenta
  | Cyan
  | Default

type style =
  { fg_color : color option
  ; bg_color : color option
  ; underlined : bool
  ; bold : bool
  ; striked : bool
  }

type ansi_view_item_kind =
  | Text of string
  | Cursor

val text : string -> ansi_view_item_kind

type ansi_view_item = position * style * ansi_view_item_kind

module type Ansi_App =
  Tea.App with type event = ansi_event and type view = ansi_view_item list

module type Ansi_Platform =
  Tea.Platform with type event = ansi_event and type view = ansi_view_item list

module Ansi_Tea_Base : sig
  type event = ansi_event
  type view = ansi_view_item list
end

module type Style_Default = sig
  val default_foreground_color : color
  val default_background_color : color
end

(** Surround strings with control sequences to render the given style *)
module type Styling = sig
  val default_style : style
  val styled : style -> string -> string
end

module Posix_style : functor (_ : Style_Default) -> Styling
module Default_style : Styling
