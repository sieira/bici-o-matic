open Utils

let () =
  if sub_list 1 2 [1; 2; 3; 4] <> [2; 3] then
    failwith "sub_list must select the requested slice";
  if nth ["first"; "second"] 1 <> "second" then
    failwith "nth must return the value at the given index";
  (match nth ["first"] 1 with
  | exception Index_out_of_bounds () -> ()
  | _ -> failwith "nth must keep the existing past-end exception");
  if utf8_to_latin1 "hola" <> "hola" then
    failwith "utf8_to_latin1 must keep ASCII unchanged";
  if utf8_to_latin1 "áéíóúñ"
     <> "\xE1\xE9\xED\xF3\xFA\xF1" then
    failwith "utf8_to_latin1 must convert two-byte UTF-8 sequences to Latin-1";
  if utf8_to_latin1 "€" <> "" then
    failwith "utf8_to_latin1 must drop characters outside Latin-1";
  if utf8_to_latin1 "\xA1" <> "" then
    failwith "utf8_to_latin1 must drop orphan continuation bytes";
  print_endline "OCaml utility tests passed"
