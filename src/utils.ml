exception Index_out_of_bounds of unit;;

(* Whether the string is a non-empty run of decimal digits. *)
let is_digits text =
	String.length text > 0 &&
	String.for_all (fun character -> character >= '0' && character <= '9') text;;

(*
	Format one amount for display and for the saved files: the decimal
	form string_of_float produces, with a zero fraction when the text
	would end in a bare point.
*)
let float_to_wire value =
	let text = string_of_float value in
	if String.ends_with ~suffix:"." text then text ^ "0" else text;;

(* Return the sublist of the given list that starts at the given index
	and has the given length. *)
let sub_list start length items =
	List.filteri (fun index _ -> index >= start && index < start + length) items;;

(* Return the element at the given index. *)
let nth items index =
	match List.nth_opt items index with
	| Some item -> item
	| None -> raise (Index_out_of_bounds ());;

(* Return the string without its first n characters. *)
let drop prefix_length text = String.sub text prefix_length (String.length text - prefix_length);;

let tail text = drop 1 text;;

let drop_two text = drop 2 text;;

(*
	Convert a UTF-8 string to Latin-1, the encoding of the X11 fonts that
	Graphics uses. Characters outside Latin-1 are dropped.
*)
let utf8_to_latin1 text =
	let buffer = Buffer.create (String.length text) in
	let rec convert index =
		if index >= String.length text then ()
		else begin
			let decoded = String.get_utf_8_uchar text index in
			if Uchar.utf_decode_is_valid decoded then begin
				let codepoint = Uchar.to_int (Uchar.utf_decode_uchar decoded) in
				if codepoint <= 0xFF then
					Buffer.add_char buffer (Char.chr codepoint)
			end;
			convert (index + Uchar.utf_decode_length decoded)
		end
	in
	convert 0;
	Buffer.contents buffer;;
