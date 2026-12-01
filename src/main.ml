open Storage;;
open Ui;;
open App;;
open Graphics;;

open_graph " 1100x500";;
set_text_size 6;;
let initial_data =
	match load_program_data () with
	| Ok data -> data
	| Error message ->
		print_endline message;
		exit 1;;
run_menu(main_menu save_program_data Clock.today (),initial_data);;
