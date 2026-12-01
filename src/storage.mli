(*
	The saved data: reads and writes the text files inherited from the
	original Caml Light version. One line per record, with the $%$ field
	separator.
*)

(* Splits one record line into its fields. *)
val tokenize : string -> string list

val string_of_customer : Model.customer -> string
val customer_of_string : string -> (Model.customer, string) result

(* Parses a date in the saved DD/MM/YYYY format. *)
val date_of_string : string -> (Model.date, string) result

(* The saved label is the same one the interface displays. *)
val string_of_operation_kind : Model.operation_kind -> string
(* Builds the kind from its saved label and its two saved numbers. *)
val operation_kind_of_string : string * int * float -> (Model.operation_kind, string) result

val string_of_operation : Model.operation -> string
val operation_of_string : string -> (Model.operation, string) result

(* Writes both channels, then closes them. *)
val save_data : out_channel * out_channel * Model.program_data -> unit

(* Reads both files and reports every error as "path:line: message". *)
val load_data : string * string -> (Model.program_data, string) result

val load_program_data : unit -> (Model.program_data, string) result

(* Writes both files atomically and reports the system message when the
	write fails; the old files stay intact in that case. *)
val save_program_data : Model.program_data -> (unit, string) result
