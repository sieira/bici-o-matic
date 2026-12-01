open Utils;;
open Model;;
open Graphics;;

(*
	The X11 fonts that Graphics uses are Latin-1 encoded, so the UTF-8
	strings in the code are converted just before drawing.
*)
let draw_string text = Graphics.draw_string (utf8_to_latin1 text);;


(*
	Report whether a string is accepted by a pattern.
	The pattern dialect:
		? matches any character
		# matches a digit
		x* repeats the element before it zero or more times
		any other character matches itself
*)
let rec matches_regex = function
	"","" -> true;
	| "",regex ->
			(* A leading element followed by * accepts the empty string; the
				rest of the pattern must still match it. *)
			if(String.length regex > 1 && regex.[1] = '*') then matches_regex ("",drop_two regex)
			else regex = "";
	| _,"" -> false;
	| _,"?*" -> true;
	| input_text,regex -> 
		let current_char = input_text.[0] in
		let current_match = regex.[0] in
		
		(* A digit element *)
		if(current_match = '#') then
			(* With repetition *)
			if(String.length (regex) > 1 && regex.[1] = '*') then
				(* Either the character is a digit and the rest of the string still
					fits the element, or the repetition ends here and the rest of the
					string fits the rest of the pattern. *)
				(current_char >= '0'&&
				 current_char <='9' &&
				 matches_regex(tail input_text,regex))
				||
				matches_regex(input_text,drop_two regex)
			else
				(* Without repetition: the character must be a digit and the rest of
					the string fits the rest of the pattern. *)
				(current_char >= '0' &&
				current_char <='9' && matches_regex(tail input_text,tail regex))
		(* Any-character element *)
		else if(current_match = '?')then
			(* With repetition *)
			if(String.length (regex) > 1 && regex.[1] = '*') then
			(* Either the rest of the string still fits the element, or the
				repetition ends here. *)
				matches_regex(tail input_text,regex)
				||
				matches_regex(input_text,drop_two regex)
		    else
				(* Without repetition: the rest of the string fits the rest of the pattern. *)
				matches_regex(tail input_text,tail regex)
		(* Literal element *)
		else
		(* With repetition *)
		if(String.length (regex) > 1 && regex.[1] = '*') then
		(* Either the character equals the element and the rest of the string
			still fits the element, or the repetition ends here. *)
			(current_char = current_match &&
			matches_regex(tail input_text,regex))
			||
			matches_regex(input_text,drop_two regex)
		(* Without repetition *)
		else
		(* The character must equal the element and the rest of the string
			fits the rest of the pattern. *)
		(current_char = current_match &&
			matches_regex(tail input_text,tail regex));;

let draw_commands commands =
	List.iter (fun (command,description) ->
		draw_string (" | "^command^": "^description)) commands;;

let draw_command_bar commands =
	begin
		set_color blue;
		fill_rect 0 0 (size_x()) 20;
		set_color white;
		moveto 0 4;
		draw_commands commands;
	end;;

type point = int*int;;
type size = int*int;;

(*
	Geometry of the drawn widgets, in pixels. The dialog box is a fixed
	rectangle; the widgets of menus and forms sit in one left-justified
	column.
*)
let dialog_left = 350;;
let dialog_top = 200;;
let dialog_width = 400;;
let dialog_height = 200;;
let widget_left = 500;;
let widget_height = 45;;
let button_width = 150;;
let widget_row_spacing = 55;;
let grid_left = 50;;
let column_width = 100;;

let affirmative_key = 'y';;
let negative_key = 'n';;

let rec run_dialog (line1,line2) = begin
		clear_graph();
		set_color blue;
		fill_rect dialog_left dialog_top dialog_width dialog_height;
		set_color white;
		fill_rect (dialog_left+3) (dialog_top+3) (dialog_width-6) (dialog_height-6);
		moveto (dialog_left+80) (dialog_top+100);
		set_color blue;
		draw_string line1;
		moveto (dialog_left+80) (dialog_top+70);
		draw_string line2;
		draw_command_bar [String.make 1 affirmative_key,"Accept";String.make 1 negative_key,"Cancel"];

		let event  = wait_next_event [Key_pressed] in
		if (event.key = affirmative_key || event.key = negative_key) then event.key
			else run_dialog (line1,line2);
	end;;

let warn_validation_error () =
	begin
			run_dialog ("Error validating form -> Retry?","");
      end;;

(* Ask what to do after the commit rejected the form: y corrects and the
	form stays open, n cancels the form. *)
let warn_commit_error message =
	run_dialog (message,"Press y to correct or n to cancel");;

(* A menu action either continues the menu loop with new data or goes back. *)
type action_result = Continue of program_data | Back of program_data;;

type action = program_data -> action_result;;

type button = {label: string; position: point; size: size; action: action};;

let draw_frame x y width height borderwidth =
	fill_rect x y width borderwidth;
	fill_rect x y borderwidth height;
	fill_rect x (y+height) width borderwidth;
	fill_rect (x+width-borderwidth) y borderwidth height;;

let draw_button (button:button) =
  let x = fst button.position in let y = snd button.position in
  let width = fst button.size in let height = snd button.size in
  begin
    set_color blue;
    draw_frame x y width height (height/10);
    moveto (x+(height/4)) (y+(height/2)-(height/8));
    draw_string button.label;
    moveto x y;
  end;;

(* Build a standard menu button at the given row offset from the bottom. *)
let menu_button label y_offset action =
	{label;position=(widget_left,(size_y()-y_offset));size=(button_width,widget_height);action};;

(* Acts as positive infinity for the max bound of non-negative numbers. *)
let unbounded = -1.0;;
let default_textbox_width = 150;;

(*
	Validation
		kind
		min (or minimum length)
		max (or maximum length)
		regex
*)
type validation = {kind: string; min: float; max: float; regex: string};;

type textbox = {
	name: string;
	position: point;
	size: size;
	text: string;
	editable: bool;
	validation: validation;
};;

(* Build a standard empty textbox at the given row offset from the bottom. *)
let form_textbox name y_offset editable validation =
	{name;position=(widget_left,(size_y()-y_offset));size=(default_textbox_width,widget_height);text="";editable;validation};;

let textbox_with_right_width (textbox:textbox) =
	{textbox with size =
		(max default_textbox_width (fst (text_size textbox.text) + 20), snd textbox.size)};;

let validate_textbox (textbox:textbox) =
	match textbox.validation with
	| {kind="int"; min; max; regex=_} ->
		(* Only a run of digits reaches the number check. Without this
			check, OCaml's int_of_string accepts forms like "0x10" and "1_000". *)
		if is_digits textbox.text then
			match int_of_string_opt textbox.text with
			| Some integer ->
				integer >= int_of_float min && (max = unbounded || integer <= int_of_float max)
			| None -> false
		else false
	| {kind="float"; min; max; regex=_} ->
		(* Both sides of the decimal point must be plain digits. Without this
			check, OCaml's float_of_string accepts forms like "0x1" and "1_000". *)
		(match String.index_opt textbox.text '.' with
		| None -> false
		| Some dot_position ->
			if is_digits (String.sub textbox.text 0 dot_position)
			&& is_digits (String.sub textbox.text (dot_position+1)
				(String.length textbox.text - dot_position - 1)) then
				(match float_of_string_opt textbox.text with
				| Some value -> value >= min && (max = unbounded || value <= max)
				| None -> false)
			else false)
	| {kind="string"; min; max; regex} ->
		if max = unbounded then
			String.length textbox.text >= int_of_float min && matches_regex (textbox.text,regex)
		else
			String.length textbox.text >= int_of_float min && String.length textbox.text <= int_of_float max && matches_regex (textbox.text,regex)
	| _ -> true;;

(* Put the string in the textbox, widening the box when the string is longer. *)
let put_string_on_textbox (textbox,input_text) =
	textbox_with_right_width {textbox with text = input_text};;

let draw_textbox (textbox,active) =
	let x = fst textbox.position in let y = snd textbox.position in
	let width = fst textbox.size in let height = snd textbox.size in
	begin
		if (validate_textbox textbox) then
			if (textbox.editable) then
				if (active) then set_color green else set_color blue
			else set_color black
		else if (active) then set_color green else set_color red;
		draw_frame x y width height (height/30);
		moveto (x+(height/4)) (y+(height/2)-(height/8));
		draw_string textbox.text;
		moveto (x-70) (y+(height/2)-(height/8));
		draw_string textbox.name;
		moveto x y;
	end;;

type menu = button list;;

let draw_menu menu =
	List.iter (fun button ->
		draw_button button;
		moveto (fst (current_point())) (snd (current_point())-widget_row_spacing))
		menu;;

let in_rectangle x y (left,top) (width,height) =
	x > left && x < left + width && y > top && y < top + height;;

let run_menu_action ((click_status:status),(menu:menu),data) =
	match List.find_opt (fun (button:button) ->
		in_rectangle click_status.mouse_x click_status.mouse_y button.position button.size) menu with
	| Some button -> button.action data
	| None -> Continue data;;

let rec run_menu = function
  (menu:menu),(data:program_data) ->
    begin
      clear_graph();
      moveto 0 (size_y()-18);
      draw_menu menu;
      let click  = wait_next_event [Button_down] in
		match run_menu_action(click,menu,data) with
		| Back data -> data
		| Continue data -> run_menu(menu, data)
    end;;

type form = {
	textboxes: textbox list;
	commit: textbox list * program_data -> (program_data, string) result;
};;

(* The textbox with the given name, or None when no textbox has it. *)
let textbox_by_id ((id:string),(textboxes:textbox list)) =
	List.find_opt (fun textbox -> textbox.name = id) textboxes;;

let draw_form (form,selected) =
	List.iteri (fun index textbox ->
		(* A textbox is active when it is the selected one. *)
		draw_textbox (textbox,selected = index);
		moveto (fst (current_point())) (snd (current_point())-widget_row_spacing))
		form.textboxes;
	draw_command_bar ["Tab","Next textbox";"Click","Select textbox";"Enter","Accept";"ESC","Cancel"];;

let select_textbox (click_status,form) =
	match List.find_index (fun (textbox:textbox) ->
		in_rectangle click_status.mouse_x click_status.mouse_y textbox.position textbox.size) form.textboxes with
	| Some index -> index
	| None -> -1;;

(* Return the same form with the textbox at index n updated by the given
	function; the index -1 means nothing is selected. *)
let update_textbox_at update form n =
	if n = -1 then form
	else
		{form with textboxes = List.mapi (fun index textbox ->
			if index = n then update textbox else textbox)
			form.textboxes};;

let put_string_on_form (input_text,form,n) =
	update_textbox_at (fun textbox -> put_string_on_textbox(textbox,input_text)) form n;;

let rec put_strings_on_form (input_texts,form,n) =
	match input_texts with
	| [] -> form
	| input_text::remaining -> put_strings_on_form (remaining,put_string_on_form(input_text,form,n),n+1);;

let type_on_form (event,form,n) =
	update_textbox_at (fun textbox ->
		if not textbox.editable then textbox
		else
			let text = textbox.text in
			if event.key = '\b' then
				if String.length text <> 0 then
					put_string_on_textbox(textbox,String.sub text 0 (String.length text-1))
				else textbox
			(* Ignore keys that do not type a visible character. *)
			else if event.key >= ' ' && event.key < '\127' then
				put_string_on_textbox(textbox,text^(String.make 1 event.key))
			else textbox)
		form n;;

let validate_form form = List.for_all validate_textbox form.textboxes;;

(* Show a form. A click selects the textbox under the pointer; typing goes
	into the selected textbox. *)
let rec run_form = function
  data,(form:form),selected ->
    begin
      clear_graph();
      moveto 0 (size_y()-18);
      draw_form (form,selected);
      let event  = wait_next_event [Button_down;Key_pressed] in
      begin
		if event.button then let new_selection = select_textbox(event,form) in run_form(data,form,new_selection);
		else 
		if (event.key = '\t') then
			if(List.length form.textboxes = selected + 1) then run_form(data,form,0)
			else run_form(data,form,selected+1)
		else if(event.key = '\r') then 
				if (validate_form form) then
					(match form.commit (form.textboxes,data) with
					| Ok data' -> data'
					| Error message ->
						if(warn_commit_error message = negative_key) then data
						else run_form(data,form,selected))
				else if(warn_validation_error()=negative_key) then data else run_form(data,form,selected)
		else if(event.key = '\027') then data
		else run_form(data,type_on_form(event,form,selected),selected);
      end;
    end;;

type grid_row = string list;;

let grid_row_of_customer (customer:customer) =
	let address =
		if String.length customer.address >= 15 then
			String.sub customer.address 0 12 ^ "..."
		else customer.address
	in
	[
		string_of_int customer.code;
		customer.name;
		customer.surname;
		string_of_int customer.age;
		address;
		customer.phone;
		string_of_int customer.sale_count;
		string_of_int customer.rental_count;
		string_of_int customer.repair_count
	];;

let grid_row_of_operation (operation:operation) = [
		string_of_int operation.operation_code;
		string_of_int operation.customer_code;
		operation_kind_label operation.kind;
		string_of_date operation.date;
		string_of_int (fst (operation_detail operation));
		float_to_wire (snd (operation_detail operation))
	];;

type grid = {title: string; columns: string list; rows: grid_row list};;

let grid_of_customer_list (customers:customer list) =
	{title="Select a customer";
	 columns=["code";"name";"surname";"age";"address";"phone";"sales";"rentals";"repairs"];
	 rows=List.map grid_row_of_customer customers};;

let grid_of_operation_list (operations:operation list) =
	{title="Operation list";
	 columns=["code";"customer";"type";"date";"detail 1";"detail 2"];
	 rows=List.map grid_row_of_operation operations};;

(*
	The sort key of one cell: whole numbers compare numerically, amounts
	compare by value, calendar dates compare year first, and other text
	compares as text.
*)
type sort_key =
	|Number of int
	|Amount of float
	|Calendar of int*int*int
	|Text of string;;

(* Parse one cell into its sort key; unknown shapes compare as text. *)
let sort_key_of_cell cell =
	match int_of_string_opt cell with
	| Some value -> Number value
	| None ->
		(match float_of_string_opt cell with
		| Some value -> Amount value
		| None ->
			(match String.split_on_char '/' cell with
			| [day;month;year] ->
				(match int_of_string_opt day,int_of_string_opt month,int_of_string_opt year with
				| Some day,Some month,Some year -> Calendar (year,month,day)
				| _ -> Text cell)
			| _ -> Text cell));;

(* Order two keys of the same kind; mixed kinds order by kind rank. *)
let compare_sort_key left right =
	let rank = function
		|Number _ -> 0
		|Amount _ -> 1
		|Calendar _ -> 2
		|Text _ -> 3
	in
	match left,right with
	|Number left_value,Number right_value -> compare left_value right_value
	|Amount left_value,Amount right_value -> compare left_value right_value
	|Calendar (left_year,left_month,left_day),Calendar (right_year,right_month,right_day) ->
		compare (left_year,left_month,left_day) (right_year,right_month,right_day)
	|Text left_value,Text right_value -> compare left_value right_value
	|_,_ -> compare (rank left) (rank right);;

(* Sort the rows by one column's cells; every cell is parsed once. *)
let sort_grid_rows (({title;columns;rows}:grid),column_id,ascending) =
	let sign = if ascending then 1 else -1 in
	let key_of_row row =
		match List.assoc_opt column_id (List.combine columns row) with
		| Some cell -> sort_key_of_cell cell
		| None -> Text "" in
	{title;columns;rows=List.map snd
		(List.sort (fun (left,_) (right,_) -> sign * compare_sort_key left right)
			(List.map (fun row -> (key_of_row row,row)) rows))};;

(* Return the same grid with only the requested page's rows (10 rows per page). *)
let page_grid ({title;columns;rows}:grid) pageno =
	{title;columns;rows=sub_list (pageno*10) 10 rows};;

let draw_cell index text =
	draw_string text;
	moveto ((index+1)*column_width) (snd(current_point()));;

let draw_row row =
	List.iteri draw_cell row;;

let draw_grid (({columns;rows;_}:grid),selected_row,selected_column) =
	List.iteri (fun index column ->
		if(selected_column = index+1) then set_color yellow else set_color white;
		draw_cell index column)
		columns;
	List.iteri (fun index row ->
		moveto grid_left (snd(current_point())-20);
		if(index+1 = selected_row) then set_color red else set_color blue;
		draw_row row)
		rows;;

let draw_grid_title ({title;_}:grid) =
	begin
		set_color blue;
		fill_rect 0 (size_y()-20) (size_x()) 20;
		set_color white;
		moveto 20 (size_y()-15);
		draw_string title;
	end;;

(* The grid loop returns the user's decision: select a row's code, delete a
	row's code, or cancel. *)
type grid_result = Selected of int | Delete of int | Cancel;;

let rec run_grid = function
	(({title=_;columns;rows} as grid):grid),selected_row,selected_column,asc,page ->
		let column_id =
			match List.nth_opt columns (selected_column-1) with
			| Some column -> column
			| None -> "" in
		let sorted_grid = sort_grid_rows(grid,column_id,asc) in
		let last_page = (List.length rows-1)/10 in
		(* The code in the first column of the selected row, when that row
			exists and its code is a number. *)
		let selected_id =
			Option.bind
				(Option.bind
					(List.nth_opt sorted_grid.rows (selected_row-1+(page*10)))
					(fun row -> List.nth_opt row 0))
				int_of_string_opt in
		begin
			clear_graph();
			draw_grid_title grid;
			draw_command_bar ["s","Next";"w","Previous";"a","Previous column";"d","Next column";"Enter","Select";"Del","Delete";"Esc","Exit";"Space","asc/desc";"z","Previous page";"x","Next page"];

			set_color blue;
			moveto grid_left (size_y()-42);
			draw_string ("Page "^string_of_int (page+1)^"/"^string_of_int(last_page+1));

			set_color black;
			fill_rect grid_left (size_y()-66) (List.length columns*column_width) 20;
			moveto grid_left (size_y()-62);

			draw_grid (page_grid sorted_grid page,selected_row,selected_column);
			let event = wait_next_event [Key_pressed] in
			match event.key with
			| 's' ->
				if(selected_row = 10) then run_grid(grid,1,selected_column,asc,page)
				else run_grid(grid,selected_row+1,selected_column,asc,page)
			| 'w' ->
				if(selected_row = 1) then run_grid(grid,10,selected_column,asc,page)
				else run_grid(grid,selected_row-1,selected_column,asc,page)
			| 'a' ->
				if(selected_column = 1) then
					let new_column = List.length columns in
						run_grid(grid,selected_row,new_column,asc,page)
				else run_grid(grid,selected_row,selected_column-1,asc,page)
			| 'd' ->
				if(selected_column = List.length columns) then
					run_grid(grid,selected_row,1,asc,page)
				else run_grid(grid,selected_row,selected_column+1,asc,page)
			| 'z' ->
				if(page = 0) then
					run_grid(grid,selected_row,selected_column,asc,last_page)
				else run_grid(grid,selected_row,selected_column,asc,page-1)
			| 'x' ->
				if(page = last_page) then
					run_grid(grid,selected_row,selected_column,asc,0)
				else run_grid(grid,selected_row,selected_column,asc,page+1)
			| ' ' -> run_grid(grid,selected_row,selected_column,not asc,page)
			(* Enter selects the row's code *)
			| '\r' ->
				(match selected_id with
				| Some id -> Selected id
				| None -> Cancel)
			(* Del deletes the row's code *)
			| '\127' ->
				(match selected_id with
				| Some id -> Delete id
				| None -> Cancel)
			| '\027' -> Cancel
			| _ -> run_grid(grid,selected_row,selected_column,asc,page)
		end;;
