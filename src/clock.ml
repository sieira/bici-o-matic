open Model;;

(* The local calendar date. *)
let today () =
	let now = Unix.localtime (Unix.time ()) in
	match make_date (now.Unix.tm_mday, now.Unix.tm_mon + 1, now.Unix.tm_year + 1900) with
	| Ok date -> date
	(* The system clock always yields a valid calendar date. *)
	| Error message -> failwith message
