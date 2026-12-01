open Model;;

(* The persisted records use the original $%$ separator. *)
let rec tokenize input_text =
	try
		let position = String.index input_text '$' in
		String.sub input_text 0 position ::
			tokenize (String.sub input_text (position + 3)
				(String.length input_text - position - 3))
	with Not_found -> [input_text];;

let string_of_customer customer =
	String.concat "$%$" [
		string_of_int customer.code;
		customer.name;
		customer.surname;
		string_of_int customer.age;
		customer.address;
		customer.phone;
		string_of_int customer.sale_count;
		string_of_int customer.rental_count;
		string_of_int customer.repair_count;
	];;

(* Parse one saved integer field. *)
let int_field label text =
	match int_of_string_opt text with
	| Some value -> Ok value
	| None -> Error (label ^ " must be a number");;

(* Parse one saved float field. *)
let float_field label text =
	match float_of_string_opt text with
	| Some value -> Ok value
	| None -> Error (label ^ " must be a number");;

let customer_of_string line =
	match tokenize line with
	| code::name::surname::age::address::phone::saved_sales::saved_rentals::saved_repairs::[] ->
		let* code = int_field "customer code" code in
		let* age = int_field "customer age" age in
		let* customer = make_customer (code,name,surname,age,address,phone) in
		let* _ = int_field "saved sales" saved_sales in
		let* _ = int_field "saved rentals" saved_rentals in
		let* _ = int_field "saved repairs" saved_repairs in
		Ok customer
	| _ -> Error "wrong number of fields";;

(* Parse one saved date in DD/MM/YYYY format. *)
let date_of_string text =
	match String.split_on_char '/' text with
	| [day;month;year] ->
		let* day = int_field "date day" day in
		let* month = int_field "date month" month in
		let* year = int_field "date year" year in
		make_date (day,month,year)
	| _ -> Error "date must be in DD/MM/YYYY format";;

(* The saved label is the same one the interface displays. *)
let string_of_operation_kind = operation_kind_label;;

(* Build the kind from its saved label and its two saved numbers. *)
let operation_kind_of_string (label,quantity,amount) =
	match label with
	|"Rental" -> Ok (Rental (quantity,amount))
	|"Sale" -> Ok (Sale (quantity,amount))
	|"Repair" -> Ok (Repair (quantity,amount))
	|id -> Error ("unknown operation type " ^ id);;

let float_to_wire value =
	let text = string_of_float value in
	if String.ends_with ~suffix:"." text then text ^ "0" else text;;

let string_of_operation operation =
	let quantity,amount = operation_detail operation in
	String.concat "$%$" [
		string_of_int operation.operation_code;
		string_of_int operation.customer_code;
		string_of_operation_kind operation.kind;
		string_of_date operation.date;
		string_of_int quantity;
		float_to_wire amount;
	];;

let operation_of_string line =
	match tokenize line with
	| code::customer_code::kind::date::quantity::amount::[] ->
		let* code = int_field "operation code" code in
		let* customer_code = int_field "operation customer code" customer_code in
		let* quantity = int_field "operation quantity" quantity in
		let* amount = float_field "operation amount" amount in
		let* kind = operation_kind_of_string (kind,quantity,amount) in
		let* date = date_of_string date in
		let* operation = make_operation (code,customer_code,kind,date) in
		Ok operation
	| _ -> Error "wrong number of fields";;

(* Write both files, then close them. *)
let save_data (customer_file,operation_file,data) =
	let data = make_program_data data.customers data.operations in
	List.iter (fun customer ->
		output_string customer_file (string_of_customer customer ^ "\n")) data.customers;
	List.iter (fun operation ->
		output_string operation_file (string_of_operation operation ^ "\n")) data.operations;
	close_out customer_file;
	close_out operation_file;;

let read_records path parse validate =
	if not (Sys.file_exists path) then Ok []
	else
		let channel = open_in path in
		Fun.protect ~finally:(fun () -> close_in channel) (fun () ->
			let rec read line previous =
				match input_line channel with
				| text ->
					let record =
						let* parsed = parse text in
						let* () = validate previous parsed in
						Ok parsed
					in
					(match record with
					| Ok record -> read (line + 1) (record :: previous)
					| Error message -> Error (Printf.sprintf "%s:%d: %s" path line message))
				| exception End_of_file -> Ok (List.rev previous)
			in read 1 []);;

let load_data (customer_file,operation_file) =
	(* Both files must exist together *)
	let check_pair file1 file2 =
		if Sys.file_exists file1 && not (Sys.file_exists file2) then
			Error (file2 ^ ": file missing while " ^ file1 ^ " exists")
		else Ok () in
	let* () = check_pair customer_file operation_file in
	let* () = check_pair operation_file customer_file in
	let* customers = read_records customer_file customer_of_string (fun previous customer ->
		if List.exists (fun other -> other.code = customer.code) previous then
			Error "duplicate customer code"
		else Ok ()) in
	let* operations = read_records operation_file operation_of_string (fun previous operation ->
		if not (customer_exists(customers,operation.customer_code)) then
			Error "operation customer does not exist"
		else if List.exists (fun other -> other.operation_code = operation.operation_code) previous then
			Error "duplicate operation code"
		else Ok ()) in
	Ok (make_program_data customers operations);;

(* The saved file names. *)
let load_program_data () =
	load_data("Customers.txt","Operations.txt");;

(*
	Write to temporary files first, then rename both, so a failure cannot
	leave the saved files half written. The old files survive every failure
	before the renames, and a failed save removes its temporary files.
*)
let save_program_data data =
	let customer_path = "Customers.txt" in
	let operation_path = "Operations.txt" in
	let data = make_program_data data.customers data.operations in
	let write_temporary path lines =
		let tmp = path ^ ".tmp" in
		let file = open_out tmp in
		(Fun.protect ~finally:(fun () -> close_out file)
			(fun () -> List.iter (fun line -> output_string file (line ^ "\n")) lines)); tmp in
	let remove tmp = try Sys.remove tmp with Sys_error _ -> () in
	try
		let customer_tmp = write_temporary customer_path (List.map string_of_customer data.customers) in
		let operation_tmp = write_temporary operation_path (List.map string_of_operation data.operations) in
		Sys.rename customer_tmp customer_path;
		Sys.rename operation_tmp operation_path;
		Ok ()
	with Sys_error message ->
		remove (customer_path ^ ".tmp");
		remove (operation_path ^ ".tmp");
		Error message;;
