open Utils

let () =
  if sub_list 1 2 [1; 2; 3; 4] <> [2; 3] then
    failwith "sub_list must select the requested slice";
  if not (is_digits "0123") then
    failwith "is_digits must accept a run of digits";
  if is_digits "" || is_digits "0x10" || is_digits "1_0" || is_digits "12a" then
    failwith "is_digits must reject empty and non-digit texts";
  if float_to_wire 15.0 <> "15.0" || float_to_wire 9.5 <> "9.5" then
    failwith "float_to_wire must give decimal text with a fraction";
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
