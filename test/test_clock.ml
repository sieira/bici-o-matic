open Clock;;
open Model;;

let check condition message =
  if condition then () else (print_endline message; flush stdout; failwith message);;

let today = today ();;
check (today.day >= 1 && today.day <= 31) "today has a plausible day";;
check (today.month >= 1 && today.month <= 12) "today has a plausible month";;
check (today.year >= 1) "today has a plausible year";;

print_endline "OCaml clock tests passed";;
flush stdout;;
