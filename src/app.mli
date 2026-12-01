(*
	The application layer: connects the menus, forms, and grids to the
	domain operations. Every change is saved before the menu state moves,
	so a failed save leaves the data unchanged.
*)

(* Writes the whole program state. *)
type save = Model.program_data -> (unit, string) result

(* Builds the main menu from the save function and the date function. *)
val main_menu : save -> (unit -> Model.date) -> unit -> Ui.menu

(* The form commits, exposed for the tests. *)
val commit_new_customer_form :
  save -> Ui.textbox list * Model.program_data -> (Model.program_data, string) result
val commit_edit_customer_form :
  save -> Ui.textbox list * Model.program_data -> (Model.program_data, string) result
val commit_new_rental_form :
  save -> (unit -> Model.date) -> Ui.textbox list * Model.program_data -> (Model.program_data, string) result
val commit_new_sale_form :
  save -> (unit -> Model.date) -> Ui.textbox list * Model.program_data -> (Model.program_data, string) result
val commit_new_repair_form :
  save -> (unit -> Model.date) -> Ui.textbox list * Model.program_data -> (Model.program_data, string) result
