open Model
open Ui
open App

let check condition message =
  if not condition then failwith message

let textbox id contents =
  {name=id;position=(0,0);size=(1,1);text=contents;editable=true;validation={kind="string";min=0.0;max=100.0;regex=""}}

let unok = function Ok value -> value | Error message -> failwith ("expected Ok: " ^ message)
let unsome = function Some value -> value | None -> failwith "expected Some"

let customer = unok (make_customer (1,"Ana","Lopez",30,"Main St","123456789"))
let the_date = unok (make_date (4,5,2026))
let sale = unok (make_operation (1,1,Sale (1,15.0),the_date))
let rental = unok (make_operation (2,1,Rental (3,25.0),the_date))
let repair = unok (make_operation (3,1,Repair (5,20.0),the_date))
let data = make_program_data [customer] [sale;rental;repair]
let date () = the_date

(* The tests save nowhere. *)
let save _ = Ok ()
let broken_save _ = Error "disk full"

let last_operation operations = List.hd (List.rev operations)

let () =
  let regex_cases = [
    ("", "", true);
    ("abc", "abc", true);
    ("abc", "abd", false);
    ("abc", "ab", false);
    ("", "#", false);
    ("1", "#", true);
    ("12", "#", false);
    ("", "#*", true);
    ("123", "#*", true);
    ("a", "#*", false);
    ("12a", "#*", false);
    ("", "?*", true);
    ("a", "?*", true);
    ("abc", "?*", true);
    ("", "?", false);
    ("a", "?", true);
    ("ab", "?", false);
    ("", "a*", true);
    ("a", "a*", true);
    ("aa", "a*", true);
    ("ab", "a*", false);
    ("", "a*b", false);
    ("b", "a*b", true);
    ("ab", "a*b", true);
    ("", "a", false);
  ] in
  List.iter (fun (text,pattern,accepted) ->
    check (matches_regex (text,pattern) = accepted)
      ("pattern \"" ^ pattern ^ "\" must " ^
       (if accepted then "" else "not ") ^ "accept \"" ^ text ^ "\""))
    regex_cases;
  let amount_grid rows = {title="Operations"; columns=["amount"]; rows} in
  check ((sort_grid_rows (amount_grid [["15."];["9.5"]], "amount", true)).rows = [["9.5"];["15."]])
    "amounts sort numerically";
  check ((sort_grid_rows (amount_grid [["15."];["9.5"]], "amount", false)).rows = [["15."];["9.5"]])
    "amounts sort descending";
  let date_grid rows = {title="Operations"; columns=["date"]; rows} in
  check ((sort_grid_rows (date_grid [["01/12/2026"];["27/11/2026"]], "date", true)).rows
         = [["27/11/2026"];["01/12/2026"]])
    "dates sort by calendar";
  check ((sort_grid_rows ({title="Customers"; columns=["name"]; rows=[["Zoe"];["Amy"]]}, "name", true)).rows
         = [["Amy"];["Zoe"]])
    "text sorts as text";
  check ((grid_of_operation_list [sale]).rows
         = [["1";"1";"Sale";"04/05/2026";"1";"15.0"]])
    "operation rows show the amount with a fraction";

  let rows = List.init 2000 (fun index -> [string_of_int (index + 1)]) in
  let large_grid = {title="Customers"; columns=["id"]; rows} in
  check ((sort_grid_rows (large_grid, "id", true)).rows = rows)
    "grid sorting must handle a large already-sorted customer list";
  let page_rows = List.init 13 (fun index -> [string_of_int (index + 1)]) in
  let second_page = page_grid {title="Customers"; columns=["id"]; rows=page_rows} 1 in
  check (second_page.rows = List.filteri (fun index _ -> index >= 10) page_rows)
    "grid paging must show the final three rows";
  check (validate_textbox {name="amount";position=(0,0);size=(1,1);text="25.0";editable=true;validation={kind="float";min=0.0;max=unbounded;regex=""}}) "valid decimal amount";
  check (not (validate_textbox {name="amount";position=(0,0);size=(1,1);text="0x1.5";editable=true;validation={kind="float";min=0.0;max=unbounded;regex=""}}))
    "float validation rejects exotic integer forms";
  check (validate_textbox {name="age";position=(0,0);size=(1,1);text="42";editable=true;validation={kind="int";min=0.0;max=150.0;regex="#*"}})
    "integer digits validate";
  check (not (validate_textbox {name="age";position=(0,0);size=(1,1);text="0x10";editable=true;validation={kind="int";min=0.0;max=150.0;regex="#*"}}))
    "integer validation rejects hexadecimal";
  check (not (validate_textbox {name="age";position=(0,0);size=(1,1);text="1_000";editable=true;validation={kind="int";min=0.0;max=150.0;regex="#*"}}))
    "integer validation rejects underscored digits";
  check (validate_textbox {name="phone";position=(0,0);size=(1,1);text="123456789";editable=true;validation={kind="string";min=9.0;max=20.0;regex="#*"}})
    "phone regex accepts digits";
  check (not (validate_textbox {name="phone";position=(0,0);size=(1,1);text="123A6789";editable=true;validation={kind="string";min=9.0;max=20.0;regex="#*"}}))
    "phone regex rejects letters";
  let fields = [textbox "code" "1"; textbox "name" "Amy";
                textbox "surname" "Lopez"; textbox "age" "30";
                textbox "address" "Main St"; textbox "phone" "123456789"] in
  let {customers;operations} = unok (commit_edit_customer_form save (fields,data)) in
  let edited = unsome (get_customer_by_code (customers,1)) in
  check (edited.name = "Amy") "editing customer changes name";
  check (operations = [sale;rental;repair]) "editing customer keeps operations";
  check (edited.sale_count = 1 && edited.rental_count = 1 && edited.repair_count = 1)
    "editing customer preserves derived operation counts";

  let rental_fields = [textbox "customer" "1"; textbox "days" "3"; textbox "amount" "25.0"] in
  let {customers;operations} = unok (commit_new_rental_form save date (rental_fields,data)) in
  check ((unsome (get_customer_by_code (customers,1))).rental_count = 2) "new rental updates count";
  check (last_operation operations = unok (make_operation (4,1,Rental (3,25.0),the_date))) "new rental uses its clock";

  let sale_fields = [textbox "customer" "1"; textbox "units" "2"; textbox "amount" "15.0"] in
  let {customers;operations} = unok (commit_new_sale_form save date (sale_fields,data)) in
  check ((unsome (get_customer_by_code (customers,1))).sale_count = 2) "new sale updates count";
  check (last_operation operations = unok (make_operation (4,1,Sale (2,15.0),the_date))) "new sale uses its clock";

  let repair_fields = [textbox "customer" "1"; textbox "age" "5"; textbox "cost" "20.0"] in
  let {customers;operations} = unok (commit_new_repair_form save date (repair_fields,data)) in
  check ((unsome (get_customer_by_code (customers,1))).repair_count = 2) "new repair updates count";
  check (last_operation operations = unok (make_operation (4,1,Repair (5,20.0),the_date))) "new repair uses its clock";

  let orphan_fields = [textbox "customer" "99"; textbox "days" "3"; textbox "amount" "25.0"] in
  check (commit_new_rental_form save date (orphan_fields,data) = Error "operation customer does not exist")
    "commit rejects an unknown customer instead of crashing";

  let nan_fields = [textbox "customer" "abc"; textbox "days" "3"; textbox "amount" "25.0"] in
  check (commit_new_rental_form save date (nan_fields,data) = Error "customer must be a number")
    "a non-numeric field rejects the commit instead of crashing";

  let hex_fields = [textbox "customer" "0x10"; textbox "days" "3"; textbox "amount" "25.0"] in
  check (commit_new_rental_form save date (hex_fields,data) = Error "customer must be a number")
    "commit rejects hexadecimal input instead of reading it as a number";

  check (commit_new_rental_form broken_save date (rental_fields,data) = Error "could not save: disk full")
    "a failed save leaves the data unchanged";
  print_endline "OCaml application tests passed"
