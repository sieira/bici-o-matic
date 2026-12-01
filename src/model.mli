(*
	The domain. Constructors and aggregate operations return the value or
	a rejection message; nothing here raises.
*)

type customer = private {
  code: int;
  name: string;
  surname: string;
  age: int;
  address: string;
  phone: string;
  sale_count: int;
  rental_count: int;
  repair_count: int;
}
type operation_counts = {sales: int; rentals: int; repairs: int}
type date = private {day: int; month: int; year: int}

(* Binds the success case of a rejection result. *)
val ( let* ) : ('a, string) result -> ('a -> ('b, string) result) -> ('b, string) result

(* Builds a date from a day, a month, and a year; rejects a day that does
	not exist in that month, including the leap-year rules. *)
val make_date : int * int * int -> (date, string) result
(* The saved and displayed format of a date. *)
val string_of_date : date -> string

val make_customer : int * string * string * int * string * string -> (customer, string) result
val next_customer_code : customer list -> int
val customer_exists : customer list * int -> bool
(* Returns None when no customer has the given code. *)
val get_customer_by_code : customer list * int -> customer option

(*
	An operation kind carries the type of the operation and its two numbers:
	rental days and amount, sale units and amount, or repair age and cost.
*)
type operation_kind = Rental of int * float | Sale of int * float | Repair of int * float
(* The English label of each kind; it is also the value saved in the files. *)
val operation_kind_label : operation_kind -> string

type operation = private {
  operation_code: int;
  customer_code: int;
  kind: operation_kind;
  date: date;
}
(* The two numbers attached to an operation. *)
val operation_detail : operation -> int * float
val make_operation : int * int * operation_kind * date -> (operation, string) result

type program_data = private {customers: customer list; operations: operation list}

(* Appends the operation; rejects an unknown customer or a duplicate code. *)
val add_operation : program_data * operation -> (program_data, string) result
val next_operation_code : operation list -> int

(* Builds the aggregate and derives the operation counters from the operations. *)
val make_program_data : customer list -> operation list -> program_data
(* Appends a new customer; rejects a code that already exists. *)
val add_customer : program_data * customer -> (program_data, string) result
(* Replaces an existing customer, keeping its position, and recomputes the counters. *)
val replace_customer : program_data * customer -> program_data
val delete_customer_from_program_data : program_data * int -> program_data
val delete_operation_from_program_data : program_data * int -> program_data
val count_operations_of_customer : customer * operation list -> operation_counts
