(* Small list and string helpers shared by the modules. *)

exception Index_out_of_bounds of unit

(* Whether the string is a non-empty run of decimal digits. *)
val is_digits : string -> bool

(* Format one amount for display and for the saved files: the decimal
	form string_of_float produces, with a zero fraction when the text
	would end in a bare point. *)
val float_to_wire : float -> string

(* Return the sublist of the given list that starts at the given index
	and has the given length. *)
val sub_list : int -> int -> 'a list -> 'a list

(* Return the element at the given index. *)
val nth : 'a list -> int -> 'a

(* Return the string without its first n characters. *)
val drop : int -> string -> string

val tail : string -> string

val drop_two : string -> string

(*
	Convert a UTF-8 string to Latin-1, the encoding of the X11 fonts that
	Graphics uses. Characters outside Latin-1 are dropped.
*)
val utf8_to_latin1 : string -> string
