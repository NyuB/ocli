open Tty

let send_chars out cmds = List.iter (Out_channel.output_char out) cmds
let send_string out s = Out_channel.output_string out s

let read_terminal_input terminal_fd =
  let ready, _, _ = Unix.select [ terminal_fd ] [] [] 0.01 in
  let buf = Bytes.create 48 in
  match List.exists (( = ) terminal_fd) ready with
  | true ->
    let read = Unix.read terminal_fd buf 0 48 in
    Bytes.sub buf 0 read |> Bytes.to_seq |> List.of_seq |> events_of_bytes
  | false -> []
;;

let read_terminal_input_loop terminal out =
  let tty_out_chars = send_chars out in
  let ask_resize_freq = 50 in
  let rec aux counter =
    match read_terminal_input terminal with
    | [] ->
      if counter = 0
      then (
        tty_out_chars ask_dimensions;
        Out_channel.flush out;
        aux ask_resize_freq)
      else aux (counter - 1)
    | cmds -> cmds
  in
  aux ask_resize_freq
;;

module type Posix_terminal = sig
  val terminal_in : Unix.file_descr
  val terminal_out : Out_channel.t

  module Style : Styling
end

module Posix_terminal_platform (T : Posix_terminal) : sig
  include Ansi_Platform with type command = Tea.no_command

  val restore_terminal_state : unit -> unit
end = struct
  include Ansi_Tea_Base

  type command = Tea.no_command

  let default_behavior_disabled term_info =
    (*
       c_icanon = false => disable special input pre processing
       echo     = false => disable auto-printing of inputs to output
    *)
    Unix.{ term_info with c_icanon = false; c_echo = false }
  ;;

  let default_behavior_enabled term_info =
    Unix.{ term_info with c_icanon = true; c_echo = true }
  ;;

  let tty_out_chars = send_chars T.terminal_out
  and tty_out_line s = send_string T.terminal_out s

  let show_cursor_if_present = function
    | Some pos ->
      tty_out_line (move pos);
      tty_out_line (show_cursor |> List.to_seq |> String.of_seq)
    | None -> ()
  ;;

  let setup () =
    let info = Unix.tcgetattr T.terminal_in in
    Unix.tcsetattr T.terminal_in Unix.TCSANOW (default_behavior_disabled info)
  ;;

  let render_item style position final_cursor_position = function
    | Text txt -> tty_out_line (T.Style.styled style txt)
    | Cursor -> final_cursor_position := Some position
  ;;

  let render view =
    tty_out_chars hide_cursor;
    tty_out_chars clear_screen;
    let cursor_position = ref None in
    List.iter
      (fun (p, s, item) ->
         tty_out_line (move p);
         render_item s p cursor_position item)
      view;
    show_cursor_if_present !cursor_position;
    Out_channel.flush T.terminal_out
  ;;

  let poll_events () = read_terminal_input_loop T.terminal_in T.terminal_out
  let handle_commands _ = ()

  let restore_terminal_state () =
    tty_out_chars clear_screen;
    tty_out_line (move { row = 1; col = 1 });
    let info = Unix.tcgetattr T.terminal_in in
    Unix.tcsetattr T.terminal_in Unix.TCSANOW (default_behavior_enabled info);
    tty_out_chars show_cursor
  ;;
end
