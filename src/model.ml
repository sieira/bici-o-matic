type customer = {
	code: int;
	name: string;
	surname: string;
	age: int;
	address: string;
	phone: string;
	sale_count: int;
	rental_count: int;
	repair_count: int;
};;

type operation_counts = {sales: int; rentals: int; repairs: int};;

(*
	Saved records are one line per record with $%$ as the field separator,
	so no field may contain the separator or a line break.
*)
let check_record_text label text =
	if String.contains text '$' || String.contains text '\n' || String.contains text '\r' then
		Error (label ^ " contains a file separator or line break")
	else Ok ();;

(* Reject with the given message when the condition fails. *)
let require condition message = if condition then Ok () else Error message;;

(* Bind the success case of a rejection result. *)
let ( let* ) value next = match value with
	| Ok value -> next value
	| Error message -> Error message;;

type date = {day: int; month: int; year: int};;

let is_leap_year year =
	year mod 4 = 0 && (year mod 100 <> 0 || year mod 400 = 0);;

(* The number of days of one month of one year. *)
let days_in_month month year =
	if month = 2 then if is_leap_year year then 29 else 28
	else if month = 4 || month = 6 || month = 9 || month = 11 then 30
	else 31;;

let make_date (day,month,year) =
	let* () = require (year >= 1) "date year must be at least 1" in
	let* () = require (month >= 1 && month <= 12) "date month must be between 1 and 12" in
	let* () = require (day >= 1 && day <= days_in_month month year)
		"date day does not exist in that month" in
	Ok {day; month; year};;

(* The saved and displayed format of a date. *)
let string_of_date date =
	Printf.sprintf "%02d/%02d/%04d" date.day date.month date.year;;

let make_customer (customer_code,name,surname,age,address,phone) =
	let* () = require (customer_code > 0) "customer code must be positive" in
	let* () = require (String.trim name <> "") "customer name must not be empty" in
	let* () = require (String.trim surname <> "") "customer surname must not be empty" in
	let* () = require (age >= 0 && age <= 150) "customer age must be between 0 and 150" in
	let* () = require (String.trim address <> "") "customer address must not be empty" in
	let* () = require (String.trim phone <> "") "customer phone must not be empty" in
	let* () = check_record_text "customer name" name in
	let* () = check_record_text "customer surname" surname in
	let* () = check_record_text "customer address" address in
	let* () = check_record_text "customer phone" phone in
	Ok {code = customer_code; name; surname; age; address; phone;
		sale_count = 0; rental_count = 0; repair_count = 0};;

let current_customer_code customers =
	List.fold_left (fun largest customer -> max largest customer.code) 0 customers;;
let next_customer_code customers = current_customer_code customers + 1;;

let customer_exists (customers,customer_code) =
	List.exists (fun customer -> customer.code = customer_code) customers;;

(* Return the customer with the given code, or None when no customer has it. *)
let get_customer_by_code (customers,customer_code) =
	List.find_opt (fun customer -> customer.code = customer_code) customers;;

(* Replace the customer with the same code, or append it when missing. *)
let rec update_customer = function
	[],customer -> [customer]
	|item::remaining,customer -> if(item.code = customer.code) then customer::remaining else item::update_customer(remaining,customer);;

(* Copy the operation counts into the customer record. *)
let customer_with_operation_counts = function
	customer,operation_counts ->
		{customer with sale_count = operation_counts.sales;
		 rental_count = operation_counts.rentals;
		 repair_count = operation_counts.repairs};;

let delete_customer (customers,customer_code) =
	List.filter (fun customer -> customer.code <> customer_code) customers;;

(*
	Operation kind: the type of the operation together with its two numbers.
		Rental (days, amount)
		Sale (units, amount)
		Repair (age of the item, cost)
*)
type operation_kind =
	| Rental of int * float
	| Sale of int * float
	| Repair of int * float;;

(* The two numbers of a kind. *)
let detail_of_kind = function
	|Rental (quantity,amount) |Sale (quantity,amount) |Repair (quantity,amount) -> quantity,amount;;

(* English label of each operation kind; it is also the value saved in the files. *)
let operation_kind_label = function
	|Rental _ -> "Rental"
	|Sale _ -> "Sale"
	|Repair _ -> "Repair";;

type operation = {
	operation_code: int;
	customer_code: int;
	kind: operation_kind;
	date: date;
};;

(* The two numbers attached to an operation. *)
let operation_detail operation = detail_of_kind operation.kind;;

let make_operation (operation_code,customer_code,kind,date) =
	let quantity,amount = detail_of_kind kind in
	let* () = require (operation_code > 0) "operation code must be positive" in
	let* () = require (customer_code > 0) "operation customer code must be positive" in
	let* () = require (quantity >= 1) "operation days, units, or age must be at least 1" in
	let* () = require (amount >= 0.0) "operation amount or cost must not be negative" in
	Ok {operation_code; customer_code; kind; date};;

let current_operation_code operations =
	List.fold_left (fun largest operation -> max largest operation.operation_code) 0 operations;;
let next_operation_code operations = current_operation_code operations + 1;;

type program_data = {customers: customer list; operations: operation list};;

let delete_operation (data,operation_code) =
	{data with operations =
		List.filter (fun operation -> operation.operation_code <> operation_code) data.operations};;

let count_operations_of_customer (customer,operations) =
	List.fold_left (fun counts operation ->
		if customer.code <> operation.customer_code then counts
		else match operation.kind with
			| Sale _ -> {counts with sales = counts.sales + 1}
			| Rental _ -> {counts with rentals = counts.rentals + 1}
			| Repair _ -> {counts with repairs = counts.repairs + 1}
	) {sales = 0; rentals = 0; repairs = 0} operations;;

(* Recompute every customer's operation counters from the stored operations. *)
let set_counters data =
	{data with customers = List.map
		(fun customer -> customer_with_operation_counts
			(customer,count_operations_of_customer (customer,data.operations))) data.customers};;

let make_program_data customers operations =
	set_counters {customers; operations};;

(* Add a new customer; reject a code that already exists. *)
let add_customer (data,customer) =
	if List.exists (fun other -> other.code = customer.code) data.customers then
		Error "customer code already exists"
	else
		Ok (set_counters {data with customers = data.customers @ [customer]});;

(* Replace an existing customer, keeping its position, and recompute the counters. *)
let replace_customer (data,customer) =
	set_counters {data with customers = update_customer (data.customers,customer)};;

let delete_customer_from_program_data = function
	data,customer_code ->
		let remaining_customers = delete_customer(data.customers,customer_code) in
		let remaining_operations = List.filter
			(fun operation -> operation.customer_code <> customer_code) data.operations in
		set_counters {customers = remaining_customers; operations = remaining_operations};;

let delete_operation_from_program_data = function
	data,operation_code -> set_counters (delete_operation(data,operation_code));;

(* Append the operation; reject an unknown customer or a duplicate code. *)
let add_operation (data,operation) =
	if not (customer_exists(data.customers,operation.customer_code)) then
		Error "operation customer does not exist"
	else if List.exists (fun previous -> previous.operation_code = operation.operation_code) data.operations then
		Error "operation code already exists"
	else
		Ok (set_counters {data with operations = data.operations @ [operation]});;
