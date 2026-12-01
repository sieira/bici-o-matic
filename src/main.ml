open Storage;;
open Ui;;
open App;;
open Graphics;;

(* The geometry of the window. *)
let window_width = 1100;;
let window_height = 500;;
let text_size = 6;;

(* Load the data, then start the interface. A load error reports on
	stderr with the program name and ends with status 1. *)
let _ =
	match load_program_data () with
	| Ok data ->
		open_graph (" " ^ string_of_int window_width ^ "x" ^ string_of_int window_height);
		set_text_size text_size;
		run_menu (main_menu save_program_data Clock.today (),data)
	| Error message ->
		prerr_endline ("bici-o-matic: " ^ message);
		exit 1;;
