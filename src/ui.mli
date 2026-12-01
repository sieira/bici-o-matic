(*
	The interface widgets: dialogs, menus, forms, and grids, drawn with the
	Graphics library.
*)

open Model

val affirmative_key : char
val negative_key : char

(* Shows two lines in a dialog box and returns the pressed key: the
	affirmative or the negative one. *)
val run_dialog : string * string -> char

(* A menu action either continues the menu loop with new data or goes back. *)
type action_result = Continue of program_data | Back of program_data
type action = program_data -> action_result
type button
type menu = button list
(* Builds a standard menu button at the given row offset from the bottom. *)
val menu_button : string -> int -> action -> button
val run_menu : menu * program_data -> program_data

(* Acts as positive infinity for the max bound of non-negative numbers. *)
val unbounded : float
type point = int * int
type size = int * int
type validation = {kind: string; min: float; max: float; regex: string}
type textbox = {
  name: string;
  position: point;
  size: size;
  text: string;
  editable: bool;
  validation: validation;
}
(* Builds a standard empty textbox at the given row offset from the bottom. *)
val form_textbox : string -> int -> bool -> validation -> textbox
val validate_textbox : textbox -> bool
(* The textbox with the given name, or None when no textbox has it. *)
val textbox_by_id : string * textbox list -> textbox option

type form = {
  textboxes: textbox list;
  commit: textbox list * program_data -> (program_data, string) result;
}
val put_string_on_form : string * form * int -> form
val put_strings_on_form : string list * form * int -> form
(* Shows a form and returns the data after its commit accepted it. *)
val run_form : program_data * form * int -> program_data

(* Reports whether a string is accepted by a pattern. *)
val matches_regex : string * string -> bool

type grid_row = string list
type grid = {title: string; columns: string list; rows: grid_row list}
val grid_of_customer_list : customer list -> grid
val grid_of_operation_list : operation list -> grid
val sort_grid_rows : grid * string * bool -> grid
(* Returns the same grid with only the requested page's rows (10 rows per page). *)
val page_grid : grid -> int -> grid
(* The grid loop returns the user's decision: select a row's code, delete a
	row's code, or cancel. *)
type grid_result = Selected of int | Delete of int | Cancel
val run_grid : grid * int * int * bool * int -> grid_result
