open Model;;
open Storage;;

let check condition message =
  if condition then () else (print_endline message; flush stdout; failwith message);;

let rejects builder message =
  check (builder () = Error message) message;;

let unok = function Ok value -> value | Error message -> failwith ("expected Ok: " ^ message);;
let unsome = function Some value -> value | None -> failwith "expected Some";;
let date day month year = unok (make_date (day,month,year));;

rejects (fun () -> make_customer (0,"Ana","Lopez",30,"Main St","123456789")) "customer code must be positive";;
rejects (fun () -> make_customer (1," ","Lopez",30,"Main St","123456789")) "customer name must not be empty";;
rejects (fun () -> make_customer (1,"Ana","Lopez",151,"Main St","123456789")) "customer age must be between 0 and 150";;
rejects (fun () -> make_customer (1,"Ana","Lopez",-1,"Main St","123456789")) "customer age must be between 0 and 150";;
check ((unok (make_customer (3,"Ana","Lopez",0,"A","1"))).age = 0) "accept youngest valid customer and legacy short fields";;
check ((unok (make_customer (3,"Ana","Lopez",150,"A","1"))).age = 150) "accept oldest valid customer";;
rejects (fun () -> make_operation (0,1,Sale (1,1.0),date 27 11 2026)) "operation code must be positive";;
rejects (fun () -> make_operation (1,1,Rental (0,1.0),date 27 11 2026)) "operation days, units, or age must be at least 1";;
rejects (fun () -> make_operation (1,1,Sale (1,-1.0),date 27 11 2026)) "operation amount or cost must not be negative";;
rejects (fun () -> make_operation (1,1,Sale (1,nan),date 27 11 2026)) "operation amount or cost must not be negative";;
rejects (fun () -> make_customer (1,"A$B","Lopez",30,"Main St","123456789")) "customer name contains a file separator or line break";;
rejects (fun () -> make_customer (1,"Ana","Lopez",30,"Main\nSt","123456789")) "customer address contains a file separator or line break";;
rejects (fun () -> make_customer (1,"Ana","Lopez",30,"Main St","123\r456")) "customer phone contains a file separator or line break";;

let first_customer = unok (make_customer (1,"Ana","Lopez",30,"Main St","123456789"));;
check (first_customer.code = 1
  && first_customer.name = "Ana"
  && first_customer.surname = "Lopez"
  && first_customer.age = 30
  && first_customer.address = "Main St"
  && first_customer.phone = "123456789"
  && first_customer.sale_count = 0
  && first_customer.rental_count = 0
  && first_customer.repair_count = 0)
  "customer constructor preserves customer fields";;
let second_customer = unok (make_customer (2,"Luis","Diaz",25,"Other St","987654321"));;
let sale = unok (make_operation (1,1,Sale (2,15.0),date 31 8 1986));;
check (sale.operation_code = 1
  && sale.customer_code = 1
  && sale.kind = Sale (2,15.0)
  && sale.date = date 31 8 1986
  && operation_detail sale = (2,15.0))
  "operation constructor preserves all fields";;
let rental = unok (make_operation (2,1,Rental (3,25.0),date 31 8 1986));;
let repair = unok (make_operation (3,1,Repair (5,20.0),date 31 8 1986));;

check (next_customer_code [first_customer;second_customer] = 3) "next customer code";;
check (next_customer_code [] = 1) "first customer code in an empty list";;
check (next_customer_code [second_customer;first_customer] = 3) "highest customer code regardless of list order";;
check (customer_exists ([first_customer;second_customer],2)) "find customer after another customer";;
check (not (customer_exists ([first_customer;second_customer],3))) "missing customer does not exist";;
check (get_customer_by_code ([second_customer;first_customer],1) = Some first_customer)
  "find customer by code regardless of list order";;
check (get_customer_by_code ([first_customer;second_customer],9) = None)
  "missing customer returns None";;
let edited_customer = unok (make_customer (1,"Amelia","Lopez",30,"Main St","123456789"));;
check (replace_customer (make_program_data [first_customer;second_customer] [],edited_customer)
  = make_program_data [edited_customer;second_customer] [])
  "replacing a customer keeps its position";;
check (add_customer (make_program_data [first_customer] [],second_customer)
  = Ok (make_program_data [first_customer;second_customer] []))
  "adding a customer appends it";;
rejects (fun () -> add_customer (make_program_data [first_customer] [],first_customer))
  "customer code already exists";;
check (next_operation_code [sale;rental] = 3) "next operation code";;
check (next_operation_code [] = 1) "first operation code in an empty list";;
check (next_operation_code [rental;sale] = 3) "highest operation code regardless of list order";;
check (customer_of_string (string_of_customer first_customer) = Ok first_customer) "customer round trip";;
check (tokenize "first$%$second$%$third" = ["first";"second";"third"])
  "split fields using the saved-file separator";;
check (operation_of_string (string_of_operation sale) = Ok sale) "operation round trip";;
check (string_of_operation sale = "1$%$1$%$Sale$%$31/08/1986$%$2$%$15.0") "operation file format";;
check (string_of_operation_kind (Sale (2,15.0)) = "Sale") "English saved operation type";;
check (List.map string_of_operation_kind [Rental (3,25.0);Sale (2,15.0);Repair (5,20.0)]
  = ["Rental";"Sale";"Repair"])
  "all operation types keep their saved values";;
check (List.map operation_kind_of_string
  [("Rental",3,25.0);("Sale",2,15.0);("Repair",5,20.0)]
  = [Ok (Rental (3,25.0));Ok (Sale (2,15.0));Ok (Repair (5,20.0))])
  "all saved operation types round trip";;
check (operation_kind_of_string ("Unknown",1,25.0) = Error "unknown operation type Unknown")
  "unknown saved operation type must be rejected";;
check ((date 29 2 2024).day = 29) "accept a leap day";;
check ((date 29 2 2000).day = 29) "accept the leap day of a century divisible by 400";;
rejects (fun () -> make_date (29,2,2025)) "date day does not exist in that month";;
rejects (fun () -> make_date (29,2,1900)) "date day does not exist in that month";;
rejects (fun () -> make_date (31,4,2026)) "date day does not exist in that month";;
rejects (fun () -> make_date (0,5,2026)) "date day does not exist in that month";;
rejects (fun () -> make_date (1,13,2026)) "date month must be between 1 and 12";;
rejects (fun () -> make_date (1,0,2026)) "date month must be between 1 and 12";;
rejects (fun () -> make_date (1,5,0)) "date year must be at least 1";;
check (string_of_date (date 1 1 2026) = "01/01/2026") "pad single-digit day and month";;
check (count_operations_of_customer (first_customer,[sale;rental]) = {sales = 1; rentals = 1; repairs = 0}) "operation counters";;
let with_all_operation_types = make_program_data [first_customer;second_customer] [sale;rental;repair];;
let reordered_data = make_program_data [second_customer;first_customer] [sale;rental;repair];;
check (List.map (fun customer -> customer.code) reordered_data.customers = [2;1])
  "recalculating counts keeps customer order";;
check (make_program_data reordered_data.customers reordered_data.operations = reordered_data)
  "recalculating counts twice does not change data";;
let counted_first = unsome (get_customer_by_code (with_all_operation_types.customers,1));;
let counted_second = unsome (get_customer_by_code (with_all_operation_types.customers,2));;
check (counted_first.sale_count = 1
  && counted_first.rental_count = 1
  && counted_first.repair_count = 1)
  "count every operation type for its customer";;
check (counted_second.sale_count = 0
  && counted_second.rental_count = 0
  && counted_second.repair_count = 0)
  "do not count another customer's operations";;

let saved_data = make_program_data [first_customer;second_customer] [sale;rental];;
check (string_of_customer (unsome (get_customer_by_code (saved_data.customers,1)))
  = "1$%$Ana$%$Lopez$%$30$%$Main St$%$123456789$%$1$%$1$%$0")
  "customer record keeps the existing saved columns and derived counts";;
let write_file path contents =
  let file = open_out path in output_string file contents; close_out file;;
write_file "customers.txt" (String.concat ""
  (List.map (fun customer -> string_of_customer customer ^ "\n") saved_data.customers));;
write_file "operations.txt" (String.concat ""
  (List.map (fun operation -> string_of_operation operation ^ "\n") saved_data.operations));;
check (load_data ("customers.txt","operations.txt") = Ok saved_data) "file storage round trip";;
check (save_program_data saved_data = Ok ()) "program save writes both files";;

let {customers;operations} = delete_operation_from_program_data
  (make_program_data [second_customer;first_customer] [sale;rental],2);;
let after_customer_deletion = delete_customer_from_program_data
  (make_program_data [first_customer;second_customer] [sale;rental],1);;
check (after_customer_deletion.customers = [second_customer]
  && after_customer_deletion.operations = [])
  "deleting a customer removes its operations";;
check (delete_customer_from_program_data (saved_data,99) = saved_data)
  "deleting a missing customer leaves data unchanged";;
check (operations = [sale]) "delete selected operation";;
check ((unsome (get_customer_by_code (customers,1))).rental_count = 0) "decrement rental counter";;
check ((unsome (get_customer_by_code (customers,1))).sale_count = 1) "preserve sale counter";;

let {customers;operations} = delete_operation_from_program_data
  (make_program_data [second_customer;first_customer] [sale;rental],1);;
check (operations = [rental]) "delete sale";;
check ((unsome (get_customer_by_code (customers,1))).sale_count = 0) "decrement sale counter";;

let {customers;operations} = delete_operation_from_program_data
  (make_program_data [second_customer;first_customer] [sale;repair],3);;
check (operations = [sale]) "delete repair";;
check ((unsome (get_customer_by_code (customers,1))).repair_count = 0) "decrement repair counter";;

let stale_customer_file = open_out "stale-customers.txt";;
output_string stale_customer_file "1$%$Ana$%$Lopez$%$30$%$Main St$%$123456789$%$9$%$9$%$9\n";;
close_out stale_customer_file;;
let stale_operation_file = open_out "stale-operations.txt";;
output_string stale_operation_file (string_of_operation sale ^ "\n" ^ string_of_operation rental ^ "\n");;
close_out stale_operation_file;;
let normalized = unok (load_data ("stale-customers.txt","stale-operations.txt"));;
check (count_operations_of_customer (unsome (get_customer_by_code (normalized.customers,1)),normalized.operations) = {sales = 1; rentals = 1; repairs = 0}) "operation counts from records";;
check ((unsome (get_customer_by_code (normalized.customers,1))).sale_count = 1) "ignore stale stored sale count";;
check ((unsome (get_customer_by_code (normalized.customers,1))).rental_count = 1) "ignore stale stored rental count";;

let read_file path =
  let file = open_in path in
  Fun.protect ~finally:(fun () -> close_in file)
    (fun () -> really_input_string file (in_channel_length file));;

let expect_file_error prefix action =
  match action () with
  | Error message when String.starts_with ~prefix message -> ()
  | Error message -> failwith ("wrong file error: " ^ message)
  | Ok _ -> failwith ("expected file error: " ^ prefix);;

(* A failed save keeps the old files and removes its temporary files. *)
check (save_program_data saved_data = Ok ()) "prepare the saved files";;
let saved_customers = read_file "Customers.txt";;
let saved_operations = read_file "Operations.txt";;
let unsaved_data = make_program_data [second_customer] [sale] in
let original_mode = (Unix.stat ".").Unix.st_perm in
Unix.chmod "." 0o555;
Fun.protect ~finally:(fun () -> Unix.chmod "." original_mode) (fun () ->
  match save_program_data unsaved_data with
  | Ok () -> failwith "expected the save to fail in an unwritable directory"
  | Error _ -> ());;
check (read_file "Customers.txt" = saved_customers) "a failed save keeps the old customers file";;
check (read_file "Operations.txt" = saved_operations) "a failed save keeps the old operations file";;
check (not (Sys.file_exists "Customers.txt.tmp")) "a failed save removes the customers temporary file";;
check (not (Sys.file_exists "Operations.txt.tmp")) "a failed save removes the operations temporary file";;

let valid_customer_line = string_of_customer first_customer ^ "\n";;
let valid_operation_line = string_of_operation sale ^ "\n";;
let invalid_customer_lines = valid_customer_line ^ "0$%$Ana$%$Lopez$%$30$%$Main St$%$123456789$%$0$%$0$%$0\n";;
write_file "bad-customers.txt" invalid_customer_lines;;
write_file "bad-customers-operations.txt" "";;
expect_file_error "bad-customers.txt:2:" (fun () -> load_data ("bad-customers.txt","bad-customers-operations.txt"));;
check (read_file "bad-customers.txt" = invalid_customer_lines) "invalid file remains unchanged";;

write_file "bad-operations-customers.txt" valid_customer_line;;
write_file "bad-operations.txt" (valid_operation_line ^ "2$%$1$%$Rental$%$27/11/2026$%$0$%$25.0\n");;
expect_file_error "bad-operations.txt:2:" (fun () -> load_data ("bad-operations-customers.txt","bad-operations.txt"));;

write_file "unknown-operations.txt"
  (valid_operation_line ^ "2$%$1$%$Unknown$%$27/11/2026$%$1$%$25.0\n");;
expect_file_error "unknown-operations.txt:2: unknown operation type Unknown"
  (fun () -> load_data ("bad-operations-customers.txt","unknown-operations.txt"));;

write_file "orphan-operations.txt" (valid_operation_line ^ "2$%$99$%$Rental$%$27/11/2026$%$3$%$25.0\n");;
expect_file_error "orphan-operations.txt:2:" (fun () -> load_data ("bad-operations-customers.txt","orphan-operations.txt"));;

write_file "bad-date-operations.txt" (valid_operation_line ^ "2$%$1$%$Rental$%$99/99/9999$%$3$%$25.0\n");;
expect_file_error "bad-date-operations.txt:2:" (fun () -> load_data ("bad-operations-customers.txt","bad-date-operations.txt"));;

write_file "duplicate-customers.txt" (valid_customer_line ^ valid_customer_line);;
expect_file_error "duplicate-customers.txt:2:" (fun () -> load_data ("duplicate-customers.txt","bad-customers-operations.txt"));;

write_file "duplicate-operations.txt" (valid_operation_line ^ valid_operation_line);;
expect_file_error "duplicate-operations.txt:2:" (fun () -> load_data ("bad-operations-customers.txt","duplicate-operations.txt"));;

write_file "crlf-customers.txt" (string_of_customer first_customer ^ "\r\n");;
write_file "crlf-operations.txt" "";;
check (load_data ("crlf-customers.txt","crlf-operations.txt") = Ok (make_program_data [first_customer] []))
  "load files with CRLF line endings";;

check (load_data ("missing-new-customers.txt","missing-new-operations.txt") = Ok (make_program_data [] [])) "empty new installation";;
expect_file_error "missing-existing-operations.txt:" (fun () -> load_data ("bad-operations-customers.txt","missing-existing-operations.txt"));;

rejects (fun () -> add_operation (make_program_data [first_customer] [sale],sale)) "operation code already exists";;
rejects (fun () -> add_operation (make_program_data [first_customer] [],unok (make_operation (2,99,Rental (3,25.0),date 27 11 2026)))) "operation customer does not exist";;

(* A deterministic generator without dependencies: the round trips of
	generated records must be exact. *)
let next_seed seed = (seed * 1103515245 + 12345) land 0x7FFFFFFF;;

let generated_word seed length =
	let rec letters index seed acc =
		if index = length then String.concat "" (List.rev acc)
		else
			let seed = next_seed seed in
			letters (index + 1) seed
				(String.make 1 (Char.chr (97 + seed mod 26)) :: acc)
	in
	letters 0 seed [];;

let generated_customer seed code =
	unok (make_customer (code,generated_word seed 5,generated_word (seed + 1) 6,
		seed mod 100,generated_word (seed + 2) 8,
		string_of_int (100000000 + seed mod 899999999)));;

let generated_operation seed code customer_code =
	let quantity = seed mod 30 + 1 in
	let amount = float_of_int (seed mod 400) /. 4.0 in
	let kind = match seed mod 3 with
		| 0 -> Rental (quantity,amount)
		| 1 -> Sale (quantity,amount)
		| _ -> Repair (quantity,amount) in
	let day = unok (make_date (seed mod 28 + 1,seed mod 12 + 1,2000 + seed mod 30)) in
	unok (make_operation (code,customer_code,kind,day));;

let property_seed = ref 42;;
for _ = 1 to 100 do
	property_seed := next_seed !property_seed;
	let customer = generated_customer !property_seed (!property_seed mod 1000 + 1) in
	check (customer_of_string (string_of_customer customer) = Ok customer)
		"generated customer round trip";
	property_seed := next_seed !property_seed;
	let operation = generated_operation !property_seed
		(!property_seed mod 1000 + 1) (!property_seed mod 100 + 1) in
	check (operation_of_string (string_of_operation operation) = Ok operation)
		"generated operation round trip"
done;;

print_endline "OCaml domain and storage tests passed";;
flush stdout;;
