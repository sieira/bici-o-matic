open Model;;
open Ui;;

(* Writes the whole program state. *)
type save = program_data -> (unit, string) result;;

(*
	Apply a change to the data, then save; the change is kept only when the
	save succeeds, so a failed save loses nothing.
*)
let apply_and_save save change data =
	match change data with
	| Error message -> Error message
	| Ok data' ->
		(match save data' with
		| Ok () -> Ok data'
		| Error message -> Error ("could not save: " ^ message));;

(*
	Entity grid loop: show the grid, ask for confirmation on every delete,
	and save the change before it is applied.
*)
let rec run_entity_grid save build_grid confirm delete data =
	match run_grid(build_grid data,1,1,true,0) with
	| Delete selected ->
		if(run_dialog(confirm selected)=affirmative_key) then
			(match apply_and_save save (fun data -> Ok (delete (data,selected))) data with
			| Ok data' -> run_entity_grid save build_grid confirm delete data'
			(* The message already carries the "could not save: " prefix
				from apply_and_save. *)
			| Error message ->
				ignore (run_dialog (message,"Nothing was changed"));
				run_entity_grid save build_grid confirm delete data)
		else run_entity_grid save build_grid confirm delete data
	| Selected code -> (data,Some code)
	| Cancel -> (data,None);;

let run_customer_grid save data =
	run_entity_grid save
		(fun data -> grid_of_customer_list(data.customers))
		(fun selected -> ("Delete customer "^string_of_int selected^"?",
			"Its operations will also be deleted"))
		delete_customer_from_program_data
		data;;

let run_operation_grid save data =
	let data',_ = run_entity_grid save
		(fun data -> grid_of_operation_list(data.operations))
		(fun selected -> ("Delete operation "^string_of_int selected^"?",""))
		delete_operation_from_program_data
		data in
	Continue data';;

(* The text of one named textbox; reject instead of raising when the
	form has no field with that name. *)
let field_text id textboxes =
	match textbox_by_id (id,textboxes) with
	| Some box -> Ok box.text
	| None -> Error ("missing field " ^ id);;

(* Read one number field; reject instead of raising when the text is not
	a run of digits. Without this check, OCaml's int_of_string accepts
	forms like "0x10" and "1_000". *)
let int_field id textboxes =
	let* text = field_text id textboxes in
	if not (Utils.is_digits text) then Error (id ^ " must be a number")
	else
		(match int_of_string_opt text with
		| Some value -> Ok value
		| None -> Error (id ^ " must be a number"));;

let float_field id textboxes =
	let* text = field_text id textboxes in
	match float_of_string_opt text with
	| Some value -> Ok value
	| None -> Error (id ^ " must be a number");;

(* Read the customer fields of a form, except the code. *)
let customer_fields textboxlist =
	let* name = field_text "name" textboxlist in
	let* surname = field_text "surname" textboxlist in
	let* address = field_text "address" textboxlist in
	let* phone = field_text "phone" textboxlist in
	let* age = int_field "age" textboxlist in
	Ok (name,surname,age,address,phone);;

let commit_new_customer_form save (textboxlist,(data:program_data)) =
	let* name,surname,age,address,phone = customer_fields textboxlist in
	let* customer = make_customer (next_customer_code data.customers,name,surname,age,address,phone) in
	apply_and_save save (fun data -> add_customer (data,customer)) data;;

let new_customer_form save = {
	textboxes = [
	form_textbox "name" 110 true {kind="string";min=1.0;max=unbounded;regex="?*"};
	form_textbox "surname" 175 true {kind="string";min=1.0;max=unbounded;regex="?*"};
	form_textbox "age" 240 true {kind="int";min=0.0;max=150.0;regex="#*"};
	form_textbox "address" 305 true {kind="string";min=6.0;max=250.0;regex="?*"};
	form_textbox "phone" 370 true {kind="string";min=9.0;max=20.0;regex="#*"};
	];
	commit = commit_new_customer_form save;
};;

let show_new_customer_form save data =
	Continue (run_form (data,new_customer_form save,-1));;

let commit_edit_customer_form save (textboxlist,(data:program_data)) =
	let* code = int_field "code" textboxlist in
	let* name,surname,age,address,phone = customer_fields textboxlist in
	let* customer = make_customer (code,name,surname,age,address,phone) in
	apply_and_save save (fun data -> Ok (replace_customer (data,customer))) data;;

let edit_customer_form save = {
	textboxes = [
	form_textbox "code" 100 false {kind="int";min=1.0;max=unbounded;regex=""};
	form_textbox "name" 165 true {kind="string";min=1.0;max=unbounded;regex="?*"};
	form_textbox "surname" 230 true {kind="string";min=1.0;max=unbounded;regex="?*"};
	form_textbox "age" 295 true {kind="int";min=0.0;max=150.0;regex="#*"};
	form_textbox "address" 360 true {kind="string";min=6.0;max=250.0;regex="?*"};
	form_textbox "phone" 425 true {kind="string";min=9.0;max=20.0;regex="#*"};
	];
	commit = commit_edit_customer_form save;
};;

let edit_users (data,form,customer_code) =
	match get_customer_by_code (data.customers,customer_code) with
	| Some customer ->
		let form = put_strings_on_form (
			[string_of_int customer_code;customer.name;customer.surname;
			string_of_int customer.age;customer.address;customer.phone],form,0) in
		run_form (data,form,-1)
	| None -> data;;

let show_edit_customer_form save data =
	let data',selection = run_customer_grid save data in
	let data' = match selection with
		| Some customer_code -> edit_users(data',edit_customer_form save,customer_code)
		| None -> data'
	in
	Continue data';;

(* Commit a new-operation form: build the kind from the quantity and the
	amount of the given fields, then apply and save it. *)
let commit_new_operation_form save build_kind quantity_field amount_field date (textboxlist,(data:program_data)) =
	let* customer_code = int_field "customer" textboxlist in
	let* quantity = int_field quantity_field textboxlist in
	let* amount = float_field amount_field textboxlist in
	let* operation = make_operation (
		next_operation_code data.operations,
		customer_code,
		build_kind quantity amount,
		date ()
	) in apply_and_save save (fun data -> add_operation (data,operation)) data;;

let new_operation_form quantity_field amount_field commit () = {
	textboxes = [
	form_textbox "customer" 175 false {kind="int";min=1.0;max=unbounded;regex=""};
	form_textbox quantity_field 240 true {kind="int";min=1.0;max=unbounded;regex=""};
	form_textbox amount_field 305 true {kind="float";min=0.0;max=unbounded;regex=""};
	];
	commit = commit;
};;

let commit_new_rental_form save date =
	commit_new_operation_form save (fun days amount -> Rental (days,amount)) "days" "amount" date;;

let new_rental_form save date () =
	new_operation_form "days" "amount" (commit_new_rental_form save date) ();;

(* Show a new-operation form after selecting the customer, filling the
	customer field with the customer's code. *)
let show_new_operation_form save build_form data =
	let data',selection = run_customer_grid save data in
	match selection with
	| Some selected_customer ->
		let the_form = put_string_on_form(string_of_int selected_customer,build_form (),0) in
		Continue (run_form (data',the_form,-1))
	| None -> Continue data';;

let show_new_rental_form save date = show_new_operation_form save (new_rental_form save date);;

let commit_new_repair_form save date =
	commit_new_operation_form save (fun age cost -> Repair (age,cost)) "age" "cost" date;;

let new_repair_form save date () =
	new_operation_form "age" "cost" (commit_new_repair_form save date) ();;

let show_new_repair_form save date = show_new_operation_form save (new_repair_form save date);;

let commit_new_sale_form save date =
	commit_new_operation_form save (fun units amount -> Sale (units,amount)) "units" "amount" date;;

let new_sale_form save date () =
	new_operation_form "units" "amount" (commit_new_sale_form save date) ();;

let show_new_sale_form save date = show_new_operation_form save (new_sale_form save date);;

let go_back data = Back data;;

let exit_program save (data:program_data) =
	match save data with
	| Ok () -> exit 0
	| Error message ->
		if run_dialog ("could not save: "^message,"Press y to exit or n to stay") = negative_key
		then Continue data
		else exit 0;;

let customer_menu save = [
	menu_button "New" 180 (show_new_customer_form save);
	menu_button "List / Edit" 245 (show_edit_customer_form save);
	menu_button "Back" 310 go_back
   ];;

let show_customer_menu save data =
	Continue (run_menu (customer_menu save,data));;

let operation_menu save date () = [
	menu_button "Rental" 130 (show_new_rental_form save date);
	menu_button "Sale" 195 (show_new_sale_form save date);
	menu_button "Repair" 260 (show_new_repair_form save date);
	menu_button "List" 325 (run_operation_grid save);
	menu_button "Back" 390 go_back
   ];;

let show_operation_menu save date data =
	Continue (run_menu (operation_menu save date (),data));;

let main_menu save date () = [
	menu_button "Customers" 180 (show_customer_menu save);
	menu_button "Operations" 245 (show_operation_menu save date);
	menu_button "Exit" 310 (exit_program save)
   ];;
