(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************                        EXCEPCIONES                   ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)
exception index_out_of_bounds of unit;;
exception index_not_found of int;;
exception id_not_found of string;;
exception unknown_operation_string of string;;



(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************                  FUNCIONES AUXILIARES                ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)
let x_of = function
  x,y -> x;;

let y_of = function
  x,y -> y;;

(*
	Devuelve dos listas
	subconjuntos que cumplen
	o no complen el criterio dado
*)
let rec partition = function
	criterio -> (function
		[] -> [],[];
		| elemento::resto ->
			let partition_resto = partition criterio resto in
				if criterio elemento then elemento::x_of(partition_resto),y_of(partition_resto)
			else x_of(partition_resto),elemento::y_of(partition_resto));;

(*
	Quick sort recibe una lista
	y un criterio de comparación (función)
	y ordena la lista.
*)
 let rec qsort = function
	menor_que -> (function
		[] -> [];
		| pivot::resto ->
			let is_less x = menor_que x pivot in
			let left,right = partition is_less resto in
			(qsort menor_que left) @ [pivot] @ (qsort menor_que right));;

(*
	Devuelve una sublista de la lista dada
	desde el elemento especificado en el primer agrumento
	tantos elementos como indica el segundo
*)
let rec sub_list = function
		0 -> (function 
			0 -> (function _ -> []);
			| len -> 
				(function
					[] -> [];
					| element::resto ->  element::(sub_list 0 (len-1) resto)
				)
		)
		| from -> (function 
			len -> 
				(function
					[] -> [];
					| element::resto ->  if(from > 0) then sub_list (from-1) len resto else raise (index_out_of_bounds())
				)
		);;
(*
	Dada una cadena de la forma elemento1$%$elemento2$%$....$%$elementoN
     devuelve una lista de cadenas de la forma [elemento1;elemento2;...;elementoN]
*)
let rec tokenize = function
	cadena -> try 
				(sub_string cadena 0 (index_char cadena `$`))
				::tokenize(sub_string cadena ((index_char cadena `$`)+3) ((string_length cadena)-((index_char cadena `$`)+3))) with
			not_Found -> [cadena];;
(*
	Dada una lista, devuelve su enésimo elemento
*)
let rec nth = function
	[] -> begin raise (index_out_of_bounds ()); end;
	| elemento::resto -> (function 0 -> elemento
					 |index -> nth resto (index-1));;


(*
	Devuelve la fecha actual en forma de cadena
	No encuentro la forma de obtenerla, por lo que devuelve
	una cadena predefinida
*)
let current_date = function
	() -> "31/08/1986";;

(*
	Dada una cadena y una expresión regular
	comprueba que la cadena se encuentre en
	el conjunto de las cadenas aceptadas
	por esa expresión
*)
let rec matches_regex = function
	"","" -> true;
	| "",regex -> (* Si la expresión regular consta solo de un carácter seguido de * entonces
				es cierto, ya que puede haber 0 o más apariciones *)
				if(string_length regex > 1 & nth_char regex 1 = `*`) then true else false;
	| cadena,"" -> false;
	| cadena,"?*" -> true;
	| cadena,regex -> 
		let current_char = nth_char cadena 0 in
		let current_match = nth_char regex 0 in
		
		(* Si debe ser un número entero *)
		if(current_match = `#`) then
			(* Si se espera la repetición del patrón *)
			if(string_length (regex) > 1 & nth_char regex 1 = `*`) then
				(* 
					Es cierto si el carácter está entre 0 y 9 y el resto de la cadena
					se ajusta a la expresión, o si siendo distinto de éstos,
					la cadena se ajusta al resto de la expresión (obviando el asterisco)
				*)
				(current_char >= `0`&
				 current_char <=`9` &
				 matches_regex(sub_string cadena 1 ((string_length cadena)-1),regex))
				or
				matches_regex(cadena,sub_string regex 2 ((string_length regex)-2))
			else
				(*
					Si no se espera repetición, es cierto si el carácter está entre 0 y 9
					y el resto de la cadena se ajusta al resto de la expresión
				*)
				(current_char >= `0` &
				current_char <=`9` & matches_regex(sub_string cadena 1 ((string_length cadena)-1),sub_string regex 1 ((string_length regex)-1)))
		(* Si es cualquier cosa *)
		else if(current_match = `?`)then
			(* Si se espera repetición *)
			if(string_length (regex) > 1 & nth_char regex 1 = `*`) then
			(*
				Es cierto si
				el resto de la cadena se ajusta a la expresión
				o la cadena se ajusta al resto de la expresión
			*)
				matches_regex(sub_string cadena 1 ((string_length cadena)-1),regex)
				or
				matches_regex(cadena,sub_string regex 2 ((string_length regex)-2))
		    else
				(*
					Si no se espera repetición, es cierto si
					el resto de la cadena se ajusta al resto de la expresion
				*)
				matches_regex(sub_string cadena 1 ((string_length cadena)-1),sub_string regex 1 ((string_length regex)-1))
		(* Si la expresión es cualquier otro carácter *)
		else
		(* Si se espera repetición *)
		if(string_length (regex) > 1 & nth_char regex 1 = `*`) then
		(* 
			Es cierto si el carácter coincide con el de la expresion
			y el resto de la cadena se ajusta a la expresión, o si siendo distinto de éstos,
			la cadena se ajusta al resto de la expresión (obviando el asterisco)
		*)
			(current_char = current_match &
			matches_regex(sub_string cadena 1 ((string_length cadena)-1),regex))
			or
			matches_regex(cadena,sub_string regex 2 ((string_length regex)-2))
		(* Si no se espera repetición *)
		else
		(*
			Es cierto si el carácter coincide con el de la expresión
			y el resto de la cadena coincide con el resto de la expresión
		*)
		(current_char = current_match &
			matches_regex(sub_string cadena 1 ((string_length cadena)-1),sub_string regex 1 ((string_length regex)-1)));;

(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************                        CLIENTES                      ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)

(* 
Cliente
  Nombre
  Apellidos
  Edad
  Direccion
  Tlf
  CCC (Automatico)
  #Operacion_1
  #Operacion_2
  #Operacion_3
*)
type customer == int*string*string*int*string*string*int*int*int;;

let ccc_of_customer = function
	((ccc,_,_,_,_,_,_,_,_):customer) -> ccc;;

let nombre_of_customer = function
	((_,nombre,_,_,_,_,_,_,_):customer) -> nombre;;

let apellidos_of_customer = function
	((_,_,apellidos,_,_,_,_,_,_):customer) -> apellidos;;

let edad_of_customer = function
	((_,_,_,edad,_,_,_,_,_):customer) -> edad;;

let direccion_of_customer = function
	((_,_,_,_,direccion,_,_,_,_):customer) -> direccion;;

let tlf_of_customer = function
	((_,_,_,_,_,tlf,_,_,_):customer) -> tlf;;

let ncompras_of_customer = function
	((_,_,_,_,_,_,n,_,_):customer) -> n;;

let nalquileres_of_customer = function
	((_,_,_,_,_,_,_,n,_):customer) -> n;;

let nreparaciones_of_customer = function
	((_,_,_,_,_,_,_,_,n):customer) -> n;;

let string_of_customer = function
	((ccc,nombre,apellidos,edad,direccion,tlf,ncompras,nalquileres,nreparaciones):customer)->
		string_of_int ccc^
		"$%$"^nombre^
		"$%$"^apellidos^
		"$%$"^string_of_int edad^
		"$%$"^direccion^
		"$%$"^tlf^
		"$%$"^string_of_int ncompras^
		"$%$"^string_of_int nalquileres^
		"$%$"^string_of_int nreparaciones;;

let customer_of_string = function
	user_line -> let elements = tokenize user_line in (
			int_of_string(nth elements 0),
			nth elements 1,
			nth elements 2,
			int_of_string(nth elements 3),
			nth elements 4,
		     nth elements 5,
			int_of_string(nth elements 6),
			int_of_string(nth elements 7),
			int_of_string(nth elements 8));;

(* 
  Dado un conjunto de datos de cliente, busca el valor más alto del ccc
*)
let rec current_ccc = function
	[] -> 0;
	|dato::resto -> max (ccc_of_customer dato) (current_ccc resto);;
(*
  Dado un conjunto de datos de cliente, busca el valor más alto del ccc y devuelve el sucesor de este número
*)
let rec next_ccc = function
	datos -> current_ccc datos + 1;;

(*
	Dada una lista de clientes y un ccc (codigo de cuenta cliente)
	devuelve verdadero si existe un cliente con ese ccc
*)
let rec customer_exists = function
	[],ccc -> false;
	|customer::resto,ccc -> (ccc_of_customer customer = ccc or customer_exists(resto,ccc));;
	
(*
	Dada una lista de clientes y un ccc (codigo de cuenta cliente)
     devuelve el cliente asociado a ese ccc, o lanza la excepción
	index not found.
*)
let rec get_customer_by_ccc = function
	[],ccc -> raise (index_not_found ccc);
	| dato::resto,ccc -> if(ccc_of_customer dato = ccc) then dato else get_customer_by_ccc (resto,ccc);;

(*
	Dada una lista de clientes, y un cliente
	devuelve la misma lista con el cliente
	actualizado, o añadido si no existia
*)
let rec update_customer = function
	[],customer -> [customer]
	|dato::resto,customer -> if(ccc_of_customer dato = ccc_of_customer customer) then customer::resto else dato::update_customer(resto,customer);;

(*
	Dado un cliente y una lista de tres enteros
	devuelve un cliente igual con los contadores
	con esos valores
*)
let rec customer_with_noperaciones = function
	customer,noperaciones -> (
		ccc_of_customer customer,
		nombre_of_customer customer,
		apellidos_of_customer customer,
		edad_of_customer customer,
		direccion_of_customer customer,
		tlf_of_customer customer,
		nth noperaciones 0,
		nth noperaciones 1,
		nth noperaciones 2);;
(*
	Dada una lista de clientes y un ccc
	devuelve la misma lista sin el cliente
	identificado por ese ccc
*)
let rec delete_customer = function
	[],ccc -> [];
	| customer::resto,ccc -> if(ccc_of_customer customer = ccc) then resto else customer::delete_customer(resto,ccc);;

let rec increase_ncompras_customer = function
	[],ccc -> raise (index_not_found ccc);
	|dato::resto,ccc -> if (ccc_of_customer dato = ccc) then
						(ccc,
						nombre_of_customer dato,
						apellidos_of_customer dato,
						edad_of_customer dato,
						direccion_of_customer dato,
						tlf_of_customer dato,
						ncompras_of_customer(dato) + 1,
						nalquileres_of_customer dato,
						nreparaciones_of_customer dato
					)::resto else dato::increase_ncompras_customer(resto,ccc);;

let rec increase_nalquileres_customer = function
	[],ccc -> raise (index_not_found ccc);
	|dato::resto,ccc -> if (ccc_of_customer dato = ccc) then
						(ccc,
						nombre_of_customer dato,
						apellidos_of_customer dato,
						edad_of_customer dato,
						direccion_of_customer dato,
						tlf_of_customer dato,
						ncompras_of_customer(dato),
						nalquileres_of_customer(dato)+1,
						nreparaciones_of_customer dato
					)::resto else dato::increase_nalquileres_customer(resto,ccc);;

let rec increase_nreparaciones_customer = function
	[],ccc -> raise (index_not_found ccc);
	|dato::resto,ccc -> if (ccc_of_customer dato = ccc) then
						(ccc,
						nombre_of_customer dato,
						apellidos_of_customer dato,
						edad_of_customer dato,
						direccion_of_customer dato,
						tlf_of_customer dato,
						ncompras_of_customer(dato),
						nalquileres_of_customer dato,
						nreparaciones_of_customer(dato)+1
					)::resto else dato::increase_nreparaciones_customer(resto,ccc);;

let rec decrease_ncompras_customer = function
	[],ccc -> raise (index_not_found ccc);
	|dato::resto,ccc -> if (ccc_of_customer dato = ccc) then
						(ccc,
						nombre_of_customer dato,
						apellidos_of_customer dato,
						edad_of_customer dato,
						direccion_of_customer dato,
						tlf_of_customer dato,
						ncompras_of_customer(dato) - 1,
						nalquileres_of_customer dato,
						nreparaciones_of_customer dato
					)::resto else dato::increase_ncompras_customer(resto,ccc);;

let rec decrease_nalquileres_customer = function
	[],ccc -> raise (index_not_found ccc);
	|dato::resto,ccc -> if (ccc_of_customer dato = ccc) then
						(ccc,
						nombre_of_customer dato,
						apellidos_of_customer dato,
						edad_of_customer dato,
						direccion_of_customer dato,
						tlf_of_customer dato,
						ncompras_of_customer(dato),
						nalquileres_of_customer(dato)-1,
						nreparaciones_of_customer dato
					)::resto else dato::increase_nalquileres_customer(resto,ccc);;

let rec decrease_nreparaciones_customer = function
	[],ccc -> raise (index_not_found ccc);
	|dato::resto,ccc -> if (ccc_of_customer dato = ccc) then
						(ccc,
						nombre_of_customer dato,
						apellidos_of_customer dato,
						edad_of_customer dato,
						direccion_of_customer dato,
						tlf_of_customer dato,
						ncompras_of_customer(dato),
						nalquileres_of_customer dato,
						nreparaciones_of_customer(dato)-1
					)::resto else dato::increase_nreparaciones_customer(resto,ccc);;

(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************                       OPERACIONES                    ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)
type tipo_operation = Alquiler | Venta | Reparacion;;

let string_of_tipo_operation = function
	Alquiler -> "Alquiler"
	|Venta -> "Venta"
	|Reparacion -> "Reparacion";;

let tipo_operation_of_string = function
	"Alquiler" -> Alquiler;
	|"Venta" -> Venta;
	|"Reparacion" -> Reparacion;
	|id -> raise (unknown_operation_string id);;


type detalle_operation == int*float;;

let string_of_detalle_operation = function
	((x,y):detalle_operation) -> string_of_int x^"$%$"^string_of_float y;;

(*
operacion
  cop
  usuario
  tipo
  fecha
  Ventas -> (importe total y numero de articulos)
  Reparaciones -> (antiguedad y coste total)
  Alquiler -> (importe numero de dias de alquiler)
*)
type operation == int*int*tipo_operation*string*detalle_operation;;

let cop_of_operation = function
	((cop,_,_,_,_):operation) -> cop;;

let customer_of_operation = function
	((_,customer,_,_,_):operation) -> customer;;

let tipo_operation_of_operation = function
	((_,_,tipo,_,_):operation) -> tipo;;

let fecha_of_operation = function
	((_,_,_,fecha,_):operation) -> fecha;;

let detalle_of_operation = function
	((_,_,_,_,detalle):operation) -> detalle;;

let string_of_operation = function
	((cop,usuario,tipo,fecha,detalle):operation) -> 
			string_of_int cop^
			"$%$"^string_of_int usuario^
			"$%$"^string_of_tipo_operation tipo^
			"$%$"^fecha^
			"$%$"^string_of_detalle_operation detalle;;

let operation_of_string = function
	operation_line -> let elements = tokenize operation_line in (
		int_of_string(nth elements 0),
		int_of_string(nth elements 1),
		tipo_operation_of_string (nth elements 2),
		nth elements 3,
		(int_of_string(nth elements 4),float_of_string(nth elements 5))
	);;

(*
	Dada una lista de operaciones y un cop
	devuelve la misma lista sin la operacion
	identificada por ese cop
*)
let rec delete_operation = function
	(lcustomers,[]),cop -> lcustomers,[];
	| (lcustomers,operation::resto),cop -> 
	if(cop_of_operation operation = cop) then
		if((tipo_operation_of_operation operation)= Alquiler) then
			(decrease_nalquileres_customer (lcustomers,customer_of_operation operation)),resto
		else if((tipo_operation_of_operation operation)= Venta) then
			(decrease_ncompras_customer (lcustomers,customer_of_operation operation)),resto
		else (decrease_nreparaciones_customer (lcustomers,customer_of_operation operation)),resto
	else lcustomers,operation::y_of(delete_operation((lcustomers,resto),cop));;

(* 
  Dado un conjunto de datos de operacion, busca el valor más alto del cop
*)
let rec current_cop = function
	[] -> 0;
	|dato::resto -> max (cop_of_operation dato) (current_cop resto);;
(*
  Dado un conjunto de datos de cliente, busca el valor más alto del ccc y devuelve el sucesor de este número
*)
let rec next_cop = function
	datos -> current_cop datos + 1;;

(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************                   DATOS DEL PROGRAMA                 ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)
(*
  Datos del programa
    Lista de clientes
    Lista de operaciones
*)
type program_data == customer list * operation list;;

let customer_list_of_program_data = function
	((lcustomers,loperations):program_data) -> lcustomers;;

let operation_list_of_program_data = function
	((lcustomers,loperations):program_data) -> loperations;;

(*
	Dados unos datos de programa y un codigo de cliente
	devuelve los datos sin el cliente identificado por el codigo
*)
let delete_customer_from_program_data = function
	((lcustomers,loperations):program_data),ccc -> delete_customer(lcustomers,ccc),loperations;;

(* 
	Dados unos datos de programa, y un codigo de operacion
	devuelve los datos sin la operacion identificada por el codigo
*)
let delete_operation_from_program_data = function
	data,cop -> delete_operation(data,cop);;

(*
	Dado un cliente y una lista de operaciones
	cuenta las operaciones realizadas por el cliente
	devuelve una lista de tres enteros
*)
let rec count_operations_of_customer = function
	((customer:customer),([]:operation list)) -> [0;0;0];
	| customer,(_,ccc,Venta,_,_)::resto ->
		let result = count_operations_of_customer(customer,resto) in
			if (ccc_of_customer customer = ccc) then [1 + nth result 0;nth result 1;nth result 2] else [nth result 0;nth result 1;nth result 2];
	| customer,(_,ccc,Alquiler,_,_)::resto -> let result = count_operations_of_customer(customer,resto) in
			if (ccc_of_customer customer = ccc) then [nth result 0;1+ nth result 1;nth result 2] else [nth result 0;nth result 1;nth result 2];
	| customer,(_,ccc,Reparacion,_,_)::resto -> let result = count_operations_of_customer(customer,resto) in
			if (ccc_of_customer customer = ccc) then [nth result 0;nth result 1;1 + nth result 2] else [nth result 0;nth result 1;nth result 2];;

(*
	Dados unos datos de programa, devuelve estos mismos datos
	sin las operaciones asociadas a clientes inexistentes
*)
let rec clean_operations = function
	lcustomers,[] -> lcustomers,[];
	|lcustomers,operation::resto -> if (customer_exists(lcustomers,customer_of_operation operation)) then lcustomers,operation::y_of(clean_operations(lcustomers,resto))
		else lcustomers,y_of(clean_operations(lcustomers,resto));;

(*
	Dados unos datos del programa,
	devuelve una versión de los mismos con
	los contadores de operacion
	coherentes con las operaciones almacenadas
*)
let rec set_counters = function
	[],loperations -> [],loperations;
	| customer::resto,loperations -> let result = count_operations_of_customer(customer,loperations) in
			customer_with_noperaciones(customer,count_operations_of_customer(customer,loperations))::x_of(set_counters(resto,loperations)),loperations;;


(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************        LECTURA Y ESCRITURA DE DATOS EN FICHEROS      ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)
let save_customer = function
	fsalida,registro->
		begin
			let linea = string_of_customer registro^"\n" in output_string fsalida linea;
		end;;

let save_op = function
	fsalida,registro ->
		begin
			let linea = string_of_operation registro^"\n" in output_string fsalida linea;
		end;;

let rec save_data = function
	fusuarios,foperations,(([],[]):program_data) -> begin
			close_out(fusuarios);
			close_out(foperations);
		      end
	|fusuarios,foperations,(([],operation::resto):program_data) -> begin
	  save_op(foperations,operation);
	  save_data(fusuarios,foperations,([],resto));
	  end
	|fusuarios,foperations,((usuario::resto,operations):program_data) -> begin
	  save_customer(fusuarios,usuario);
	  save_data(fusuarios,foperations,(resto,operations));
	  end;;


let rec load_customers = function
	fusuarios -> try let customer_line = input_line fusuarios
				in customer_of_string (customer_line)::load_customers(fusuarios)
				with End_of_file -> begin close_in(fusuarios); []; end;;

let rec load_operations = function
	foperations -> try let operation_line = input_line foperations
				in operation_of_string (operation_line)::load_operations(foperations)
				with End_of_file -> begin close_in(foperations); []; end;;

let load_data = function
	fusuarios,foperations -> begin
		let customers = try load_customers(open_in(fusuarios)) with sys__Sys_error fusuarios -> [] in
		let operations = try load_operations(open_in(foperations)) with sys__Sys_error fusuarios -> [] in
		customers,operations;
	end;;



(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************                    INTERFAZ GRÁFICA                  ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)

(**************************************         Inicializacion y constantes         ***********************************)
#open "graphics";; open_graph ":0.0 1100x500";;
let BackRetVal = -100;;
(* El tamaño del texto se establece a 6 por compatibilidad, ya que set_text_size no funciona en linux y este es el valor por defecto *)
set_text_size 6;;

(**********************************************         PRIMITIVAS         ********************************************)
let rec draw_commands = function
	[] -> ();
	| (command,description)::resto ->
	begin
		draw_string (" | "^command^": "^description);
		draw_commands(resto);
	end;;

let draw_command_bar = function
	commands ->
	begin
		set_color blue;
		fill_rect 0 0 (size_x()) 20;
		set_color white;
		moveto 0 4;
		draw_commands commands;
	end;;

(*
Punto
  coordenada x
  coordenada y
*)
type point == int*int;;
(*
Tamaño
  anchura
  altura
*)
type size == int*int;;

(**********************************************          DIALOGOS          ********************************************)
let AffirmativeKey = `y`;;
let NegativeKey = `n`;;

type dialog == string;;

let rec run_dialog = function
	texto1,texto2 -> begin
		clear_graph();
		set_color blue;
		fill_rect 350 200 400 200;
		set_color white;
		fill_rect 353 203 394 194;
		moveto 430 300;
		set_color blue;
		draw_string texto1;
		moveto 430 270;
		draw_string texto2;
		draw_command_bar [string_of_char AffirmativeKey,"Aceptar";string_of_char NegativeKey,"Cancelar"];

		let event  = wait_next_event [Key_pressed] in
		if (event.key = AffirmativeKey || event.key = NegativeKey) then event.key
			else run_dialog (texto1,texto2);
	end;;

let rec warn_validation_error = function
	() ->
	begin
			run_dialog ("Error Validando Form -> Reintentar?","");
      end;;

(**********************************************          ACCIONES          ********************************************)
type action_result == program_data*unit*int;;

let data_of_action_result = function
	((data,_,_):action_result) -> data;;

let value_of_action_result = function
	((_,_,result):action_result) -> result;;

type action == program_data -> action_result;;


(**********************************************          BOTONES           ********************************************)
(*
  Botón
    identificador
    posición
    tamaño
    acción asociada
*)
type button == string*point*size*action;;

let texto_of_button = function
	((text,_,_,_):button) -> text;;

let posicion_of_button = function
	((_,posicion,_,_):button) -> posicion;;

let x_of_button = function
	((_,posicion,_,_):button) -> x_of posicion;;

let y_of_button = function
	((_,posicion,_,_):button) -> y_of posicion;;

let tamano_of_button = function
	((_,_,tamano,_):button) -> tamano;;

let width_of_button = function
	((_,_,tamano,_):button) -> x_of tamano;;

let height_of_button = function
	((_,_,tamano,_):button) -> y_of tamano;;

let action_of_button = function
	((_,_,_,action):button) -> action;;

let draw_button = function
  boton ->
  let x = x_of_button boton in let y = y_of_button boton in
  let width = width_of_button boton in let height = height_of_button boton in
  begin
    set_color blue;

    let borderwidth = (height/10) in
    begin
      fill_rect x y width borderwidth;
      fill_rect x y borderwidth height;
      fill_rect x (y+height) width borderwidth;
      fill_rect (x+width-borderwidth) y borderwidth height;
    end;

    moveto (x+(height/4)) (y+(height/2)-(height/8));
    draw_string (texto_of_button boton);
    moveto x y;
  end;;
(**********************************************         TEXTBOXES          ********************************************)
let Infinity = -1.0;; (* Se supone que es el infinito positivo cuando se usan flotantes positivos *)
let Validation_Error = -1;;
let Default_textbox_width = 150;;

(*
	Validation
		tipo
		minimo (o longitud minima)
		maximo (o longitud maxima)
		regexp
*)
type validation == string * float * float * string;;

let type_of_validation = function
	((tipo,_,_,_):validation) -> tipo;;

let min_of_validation = function
	((_,min,_,_):validation) -> min;;

let max_of_validation = function
	((_,_,max,_):validation) -> max;;

let regex_of_validation = function
	((_,_,_,regex):validation) -> regex;;


(*
  Textbox 
    nombre
    posición
    tamaño
    contenido 
    editable
    validacion
*)
type textbox == string*point*size*string*bool*validation;;

let name_of_textbox = function
	((name,_,_,_,_,_):textbox) -> name;;

let posicion_of_textbox = function
	((_,point,_,_,_,_):textbox) -> point;;

let x_of_textbox = function
	((_,point,_,_,_,_):textbox) -> x_of point;;

let y_of_textbox = function
	((_,point,_,_,_,_):textbox) -> y_of point;;

let tamano_of_textbox = function
	((_,_,size,_,_,_):textbox) -> size;;

let width_of_textbox = function
	((_,_,size,_,_,_):textbox) -> x_of size;;

let height_of_textbox = function
	((_,_,size,_,_,_):textbox) -> y_of size;;

let texto_of_textbox = function
	((_,_,_,text,_,_):textbox) -> text;;

let is_textbox_editable = function
	((_,_,_,_,editable,_):textbox) -> editable;;

let validation_of_textbox = function
	((_,_,_,_,_,validation):textbox) -> validation;;

(*
	Dado un textbox, devuelve el mismo textbox con la
	longitud adecuada a su contenido
*)
let textbox_with_right_width = function
	((name,position,(width,height),text,editable,validation):textbox) ->
		(name,position,(max Default_textbox_width (x_of(text_size text)+20),height),text,editable,validation);;

(*
	Devuelve el estado de validacion de un textbox
*)
let validate_textbox = function
	((_,_,_,text,_,(("int",min,max,regex):validation)):textbox) ->
	begin
		try
			let entero = int_of_string(text) in
				if (max = Infinity) then (entero >= int_of_float(min))
				else (entero >= int_of_float (min) && entero <= int_of_float (max))
		with Failure fallo -> false
	end;
	|((x,y,z,text,k,(("float",min,max,regex):validation)):textbox) ->
	begin
		try
			(*
				En primer lugar se comprueba que el formato sea correcto, ya que
				float_of_string devuelve 0 cuando la cadena no representa un float
			*)
			let dot_position = (index_char text `.`) in
			let parte_entera = int_of_string(sub_string text 0 dot_position) in
			let parte_decimal = int_of_string(sub_string text (dot_position+1) ((string_length text)-dot_position-1)) in
				if(max = Infinity) then (float_of_string text >= min)
				else (float_of_string text >= min && float_of_string text <= max)
		with Not_found -> false | Failure fallo -> false
	end;
	|((_,_,_,text,_,(("string",min,max,regex):validation)):textbox) ->
		if(max = Infinity) then
			(string_length (text) >= int_of_float(min) & matches_regex (text,regex))
		else
		(string_length (text) >= int_of_float(min) & string_length (text) <= int_of_float (max) & matches_regex (text,regex));
	|((_,_,_,text,_,((tipo,min,max,regex):validation)):textbox) -> true;;

(*
	Pone una cadena en un textbox, y si es más larga que el propio textbox, lo amplia
*)
let put_string_on_textbox = function
	(textbox:textbox),cadena -> textbox_with_right_width((name_of_textbox textbox,posicion_of_textbox textbox,tamano_of_textbox textbox, cadena, is_textbox_editable textbox, validation_of_textbox textbox));;

(*
	Dibuja un textbox
*)
let draw_textbox = function
	textbox,active ->
	let x = x_of_textbox textbox in let y = y_of_textbox textbox in
	let width = width_of_textbox textbox in let height = height_of_textbox textbox in
	begin
		if (validate_textbox textbox) then
			if (is_textbox_editable textbox) then
				if (active) then set_color green else set_color blue
			else set_color black
		else if (active) then set_color green else set_color red;
		let borderwidth = (height/30) in
		begin
			fill_rect x y width borderwidth;
			fill_rect x y borderwidth height;
			fill_rect x (y+height) width borderwidth;
			fill_rect (x+width-borderwidth) y borderwidth height;
		end;

		moveto (x+(height/4)) (y+(height/2)-(height/8));
		draw_string (texto_of_textbox textbox);
		moveto (x-70) (y+(height/2)-(height/8));
		draw_string (name_of_textbox textbox);
		moveto x y;
	end;;

(**********************************************            MENUES          ********************************************)
(*
   Menu
     Es una lista de botones
*)
type menu == button list;;

let button_list_of_menu = function
	(botones:menu) -> botones;;

let rec draw_menu = function
	([]:menu) -> ();
	| ((boton::resto):menu) ->
	begin
	  draw_button boton;
	  moveto (x_of (current_point())) (y_of (current_point())-55);
	  draw_menu (resto);
	end;;

(* 
  Se ha pulsado un botón si las coordenadas coincidencon el área que ocupa.
  dicho botón
 *)
let rec run_menu_action = function
    (punto:status),([]:menu),(data:program_data) -> (data,(),1);
    | (punto:status),((boton::resto):menu),(data:program_data) ->
      let x = punto.mouse_x in let y = punto.mouse_y in
      if (
	 x > x_of_button boton &&
	 x < x_of_button boton + width_of_button boton &&
	 y > y_of_button boton &&
	 y < y_of_button boton + height_of_button boton
	)
      then (action_of_button boton) data
      else run_menu_action(punto,resto,data);;

let rec run_menu = function
  (menu:menu),(data:program_data) ->
    begin
      clear_graph();
      moveto 0 (size_y()-18);
      draw_menu menu;
      let click  = wait_next_event [Button_down] in
		let action_result = run_menu_action(click,menu,data) in
		if value_of_action_result action_result <> BackRetVal then
      		run_menu(button_list_of_menu menu, data_of_action_result action_result)
		else data;
    end;;

(**********************************************         FORMULARIOS        ********************************************)
(*
   Formulario
     [TODO]lista de etiquetas
     lista de textboxes
     función commit
*)
type form == textbox list * (textbox list*program_data -> program_data);;

let textbox_list_of_form = function
	((tlist,func):form) -> tlist;;

let rec textbox_by_id = function
	(id:string),([]:textbox list) -> raise (id_not_found id);
	| id,textbox::resto -> if name_of_textbox textbox = id then textbox else textbox_by_id(id,resto);;

let action_of_form = function
	((textboxes,action):form) -> action;;

let rec draw_form = function
	(([],_):form),selected,curr -> ();
	| ((textbox::resto,func):form),selected,curr ->
	begin
		(* Se considera activo si el seleccionado es el actual *)
		draw_textbox (textbox,(selected=curr));
		moveto (x_of (current_point())) (y_of (current_point())-55);
		draw_form ((resto,func),selected,curr+1);
		draw_command_bar ["Tab","Siguiente textbox";"Click","Seleccionar textbox";"Enter","Aceptar";"ESC","Cancelar"];
	end;;

(*
	Dado un status resultado de un
	evento de click, y un form
	selecciona el textbox del form que
	se encuentra en esas coordenadas
*)
let rec select_textbox = function
    _,(([],_):form),_ -> -1;
    | punto,((textbox::resto,func):form),n ->
      let x = punto.mouse_x in let y = punto.mouse_y in
      if (
	 x > x_of_textbox textbox &&
	 x < x_of_textbox textbox + width_of_textbox textbox &&
	 y > y_of_textbox textbox &&
	 y < y_of_textbox textbox + height_of_textbox textbox
	)
      then n
      else select_textbox(punto,(resto,func),n+1);;

(*
	Devuelve un form igual al dado con el textbox oportuno actualizado
	con la cadena dada
*)
let rec put_string_on_form = function
	cadena,(formulario:form),-1 -> formulario;(* El valor -1 indica que no hay nada seleccionado *)
	| cadena,(([],func):form),selected -> ([],func);
	| cadena,((textbox::resto,func):form),0 -> 
			let texto = texto_of_textbox textbox in
			(put_string_on_textbox(textbox,cadena)::resto,func);
	| cadena,((textbox::resto,func):form),n -> (textbox::textbox_list_of_form (put_string_on_form(cadena,(resto,func),n-1)),func);;
(*
    Devuelve un form igual al dado con el textbox oportuno actualizado
    acorde a la tecla cuya informacion se guarda en el evento
*)
let rec type_on_form = function
	event,(formulario:form),-1 -> formulario;(* El valor -1 indica que no hay nada seleccionado *)
	| event,(([],func):form),selected -> ([],func);
	| event,((textbox::resto,func):form),0 -> 
			let texto = texto_of_textbox textbox in
			if (is_textbox_editable textbox) then
				if(int_of_char event.key = 8) then
					if(string_length texto <> 0) then
						(put_string_on_textbox(textbox,sub_string texto 0 (string_length texto-1))::resto,func)
					else (textbox::resto,func)
				else (put_string_on_textbox(textbox,texto^string_of_char event.key)::resto,func)
			else (textbox::resto,func);
	| event,((textbox::resto,func):form),n -> (textbox::textbox_list_of_form (type_on_form(event,(resto,func),n-1)),func);;

let rec validate_form = function
	(([],func):form) -> true;
	| ((textbox::resto,func):form) -> validate_textbox textbox & validate_form(resto,func);;

(*
  Muesta un formulario por pantalla, si se hace click, se selecciona el textbox correspondiente
  si se escribe, se escribe en el textbox seleccionado
*)
let rec run_form = function
  data,form,selected ->
    begin
      clear_graph();
      moveto 0 (size_y()-18);
      draw_form (form,selected,0);
      let event  = wait_next_event [Button_down;Key_pressed] in
      begin
		if event.button then let new_selection = select_textbox(event,form,0) in run_form(data,form,new_selection);
		else 
		if (int_of_char event.key = 9) then
			if(list_length (textbox_list_of_form form) = selected + 1) then run_form(data,form,0)
			else run_form(data,form,selected+1)
		else if(int_of_char event.key = 13) then 
				if (validate_form form) then ((action_of_form form) (textbox_list_of_form form,data))
				else if(warn_validation_error()=NegativeKey) then data else run_form(data,form,selected)
		else if(int_of_char event.key = 27) then data
		else run_form(data,type_on_form(event,form,selected),selected);
      end;
    end;;

(**********************************************            GRIDS              *****************************************)
(*
   Grid_row
     lista de valores de la fila
*)
type grid_row == string list;;

let grid_row_of_customer = function
	customer -> 
		let direccion = direccion_of_customer customer in 
			try
				let direccion_red = sub_string direccion 0 15 in [
					string_of_int(ccc_of_customer(customer));
					nombre_of_customer customer;
					apellidos_of_customer customer;
					string_of_int(edad_of_customer(customer));
					sub_string direccion_red 0 12^"...";
					tlf_of_customer customer;
					string_of_int(ncompras_of_customer(customer));
					string_of_int(nalquileres_of_customer(customer));
					string_of_int(nreparaciones_of_customer(customer))]
			with Invalid_argument sub_string -> [
					string_of_int(ccc_of_customer(customer));
					nombre_of_customer customer;
					apellidos_of_customer customer;
					string_of_int(edad_of_customer(customer));
					direccion;
					tlf_of_customer customer;
					string_of_int(ncompras_of_customer(customer));
					string_of_int(nalquileres_of_customer(customer));
					string_of_int(nreparaciones_of_customer(customer))];;

let grid_row_of_operation = function
	operation -> [
				string_of_int (cop_of_operation operation);
				string_of_int (customer_of_operation operation);
				string_of_tipo_operation (tipo_operation_of_operation operation);
				fecha_of_operation operation;
				string_of_int (x_of (detalle_of_operation(operation)));
				string_of_float (y_of (detalle_of_operation(operation)))
			];;

let rec grid_row_list_of_customer_list = function
	[] -> [];
	| customer::resto -> grid_row_of_customer customer::grid_row_list_of_customer_list resto;;

let rec grid_row_list_of_operation_list = function
	[] -> [];
	| operation::resto -> grid_row_of_operation operation::grid_row_list_of_operation_list resto;;

(*
  Grid
    titulo
    lista de identificadores de columnas
    lista de filas
*)
type grid == string*string list*grid_row list;;

let title_of_grid = function
	((title,_,_):grid) -> title;;

let grid_columns_of_grid = function
	((_,columns,_):grid) -> columns;;

let grid_rows_of_grid = function
	((_,_,lista):grid) -> lista;;

let grid_of_customer_list = function
	(lcustomer:customer list) -> "Seleccione un cliente",["ccc";"nombre";"apellidos";"edad";"direccion";"tlf";"compras";"alquileres";"reparaciones"],grid_row_list_of_customer_list lcustomer;;

let grid_of_operation_list = function
	(loperation:operation list) -> "Lista de operaciones",["cop";"ccc";"tipo";"fecha";"detalle 1";"detalle 2"],grid_row_list_of_operation_list loperation;;


(*
	Dada una fila y un identificador de columna,
	devuelve la celda que corresponde a esas coordenadas
*)
let rec get_cell_of_row = function
	id,[],[] -> raise (id_not_found id);
	| id,cell::resto_fila,columna::resto_columnas -> if(columna=id) then cell else get_cell_of_row(id,resto_fila,resto_columnas);
	| _,_,_ -> raise (index_out_of_bounds());;

(*
	Dado un grid devuelve este grid
	con sus filas ordenadas
	de acuerdo a la columna seleccionada
	de forma ascendente o descendente.
*)
let rec sort_grid_rows = function
	((titulo,columnas,filas):grid),column_id,true ->
		let menor_que = (function fila1 -> (function fila2 -> 
			let cadena1 = get_cell_of_row(column_id,fila1,columnas) and cadena2 = get_cell_of_row(column_id,fila2,columnas) in 
			try
				int_of_string cadena1 < int_of_string cadena2
			with Failure fallo -> le_string cadena1 cadena2)) in
			titulo,columnas,qsort menor_que filas;
	|((titulo,columnas,filas):grid),column_id,false ->
		let menor_que = (function fila1 -> (function fila2 -> 
			let cadena1 = get_cell_of_row(column_id,fila2,columnas) and cadena2 = get_cell_of_row(column_id,fila1,columnas) in 
			try
				int_of_string cadena1 < int_of_string cadena2
			with Failure fallo -> le_string cadena1 cadena2)) in
			titulo,columnas,qsort menor_que filas;;

(*
	Dado un grid, devuelve el mismo grid conteniendo solo
	los elementos de la página solicitada (páginas de 10 elementos)
*)
let rec page_grid = function
	((titulo,columnas,filas):grid) -> (function pageno -> 
		(titulo,columnas,sub_list (pageno*10) 10 filas)
	);;

(*
	Pinta una fila de un grid
*)
let rec draw_row = function
	[],_ -> ();
	| attr::resto,index -> 
		begin
			 draw_string attr;
			 moveto (index*100) (y_of(current_point()));
			 draw_row (resto,index+1);
		end;;

let rec draw_grid = function
	((_,[],[]):grid),_,selected_row,selected_column -> ();
	| ((title,[],row::resto):grid),index,selected_row,selected_column -> begin 
						moveto 50 (y_of(current_point())-20);
					 	if (index=selected_row) then set_color red
					 	else set_color blue;
						draw_row(row,1);
						draw_grid((title,[],resto),index+1,selected_row,selected_column); end;
	| ((title,columna::resto,grid_rows):grid),index,selected_row,selected_column -> begin
									if(selected_column = index) then set_color yellow else set_color white;
									draw_string columna;
									moveto (index*100) (y_of(current_point()));
									(* Cuando se pinta el último elemento, el índice vuelve a ser 1 *) 
									if(resto = []) then draw_grid((title,resto,grid_rows),1,selected_row,selected_column) else
									draw_grid((title,resto,grid_rows),index+1,selected_row,selected_column);
								end;;

let rec draw_grid_title = function
	((title,_,_):grid) ->
		begin
			set_color blue;
			fill_rect 0 (size_y()-20) (size_x()) 20;
			set_color white;
			moveto 20 (size_y()-15);
			draw_string title;
		end;;

let rec run_grid = function
	grid,selected_row,selected_column,asc,page ->
		let sorted_grid = sort_grid_rows(grid,nth (grid_columns_of_grid grid) (selected_column-1),asc) in
		begin
			clear_graph();
			draw_grid_title grid;
			draw_command_bar ["s","Siguiente";"w","Anterior";"a","Columna Anterior";"d","Columna Siguiente";"Enter","Seleccionar";"Del","Eliminar";"Esc","Salir";"_","asc/desc";"z","Pagina Anterior";"y","Pagina Siguiente"];

			set_color blue;
			moveto 50 (size_y()-42);
			draw_string ("Pagina "^string_of_int (page+1)^"/"^string_of_int(((list_length(grid_rows_of_grid grid)-1)/10)+1));

			set_color black;
			fill_rect 50 (size_y()-66) (list_length(grid_columns_of_grid grid)*100) 20;
			moveto 50 (size_y()-62);

			draw_grid (page_grid sorted_grid page,1,selected_row,selected_column);
			let event = wait_next_event [Key_pressed] in
			begin
				if (event.key = `s`) then
					if(selected_row = 10) then run_grid(grid,1,selected_column,asc,page)
					else run_grid(grid,selected_row+1,selected_column,asc,page)
				else if (event.key = `w`) then
					if(selected_row = 1) then run_grid(grid,10,selected_column,asc,page)
					else run_grid(grid,selected_row-1,selected_column,asc,page)
				else if (event.key = `a`) then
					if(selected_column = 1) then
						let new_column = list_length(grid_columns_of_grid grid) in 
							run_grid(sort_grid_rows(grid,nth (grid_columns_of_grid grid) (selected_column-1),asc),selected_row,new_column,asc,page)
					else run_grid(sort_grid_rows(grid,nth (grid_columns_of_grid grid) (selected_column-1),asc),selected_row,selected_column-1,asc,page)
				else if (event.key = `d`) then
					if(selected_column = list_length(grid_columns_of_grid grid)) then
					run_grid(sort_grid_rows(grid,nth (grid_columns_of_grid grid) (selected_column-1),asc),selected_row,1,asc,page)
					else run_grid(grid,selected_row,selected_column+1,asc,page)
				else if (event.key = `z`) then
					if(page = 0) then
					run_grid(grid,selected_row,selected_column,asc,(list_length(grid_rows_of_grid grid)-1)/10)
					else run_grid(grid,selected_row,selected_column,asc,page-1)
				else if (event.key = `x`) then
					if(page = (list_length(grid_rows_of_grid grid)-1)/10) then
					run_grid(grid,selected_row,selected_column,asc,0)
					else run_grid(grid,selected_row,selected_column,asc,page+1)
				else if (int_of_char event.key = 32) then
					run_grid(sort_grid_rows(grid,nth (grid_columns_of_grid grid) (selected_column-1),asc),selected_row,selected_column,not asc,page)
				(* Si se pulsa enter *)
				else if (int_of_char event.key = 13) then
					(* Se devuelve la primera columna de la fila seleccionada salvo que no exista*)
					try nth (nth (grid_rows_of_grid sorted_grid) (selected_row-1+(page*10))) 0 with index_out_of_bounds () -> "-1"
 				(* Si se pulsa suprimir se devuelve d seguido de la primera columna de la fila seleccionada *)
				else if (int_of_char event.key = 127) then
					
					"d"^(try nth (nth (grid_rows_of_grid sorted_grid) (selected_row-1+(page*10))) 0 with index_out_of_bounds () -> "-1")
				else if (int_of_char event.key = 27) then "-1"
				else run_grid(grid,selected_row,selected_column,asc,page);
      		end;
		end;;


(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************                    INICIALIZACIÓN                    ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)
let DatosIniciales = set_counters(clean_operations(load_data("Clientes.txt","Operaciones.txt")));;

let rec run_customer_grid = function 
	data -> let ret_val = run_grid(grid_of_customer_list(customer_list_of_program_data(data)),1,1,true,0) in
			if ((nth_char ret_val 0) = `d`) then let selected = int_of_string (sub_string ret_val 1 ((string_length(ret_val))-1)) in
				if(run_dialog("Realmente desea eliminar el cliente "^string_of_int selected^"?","Se eliminarán también las operaciones asociadas")=AffirmativeKey) then
					run_customer_grid(delete_customer_from_program_data(data,selected))
				else run_customer_grid(data)
			else clean_operations(data),(),int_of_string ret_val;;

let rec run_operation_grid = function
	data -> let ret_val = run_grid(grid_of_operation_list(operation_list_of_program_data(data)),1,1,true,0) in
			if ((nth_char ret_val 0) = `d`) then let selected = int_of_string (sub_string ret_val 1 ((string_length(ret_val))-1)) in
				if(run_dialog("Realmente desea eliminar la operacion "^string_of_int selected,"")=AffirmativeKey) then
					run_operation_grid(delete_operation_from_program_data(data,selected))
				else run_operation_grid(data)
			 else data,(),int_of_string ret_val;;

let select_user = function
	data -> begin
			let action_result = run_customer_grid data in
			data_of_action_result(action_result),value_of_action_result(action_result);
		   end;;

(*
  Recibe un formulario y un conjunto de datos de cliente,
  devuelve el conjunto de datos que incluye al final el
  cliente descrito por el formulario con el siguiente ccc
  disponible
*)
let rec commit_alta_customer_form = function
	textboxlist,((datos,operations):program_data) -> update_customer (datos ,(next_ccc datos,
					   texto_of_textbox (textbox_by_id("nombre",textboxlist)),
					   texto_of_textbox (textbox_by_id("apellidos",textboxlist)),
					   int_of_string (texto_of_textbox (textbox_by_id("edad",textboxlist))),
					   texto_of_textbox (textbox_by_id("direccion",textboxlist)),
					   texto_of_textbox (textbox_by_id("tlf",textboxlist)),
					   0,0,0)),operations;;

let Alta_Cliente_Form = [
	"nombre",(500,(size_y()-110)),(Default_textbox_width,45),"",true,("string",1.0,Infinity,"?*");
	"apellidos",(500,(size_y()-175)),(Default_textbox_width,45),"",true,("string",1.0,Infinity,"?*");
	"edad",(500,(size_y()-240)),(Default_textbox_width,45),"",true,("int",0.0,150.0,"#*");
	"direccion",(500,(size_y()-305)),(Default_textbox_width,45),"",true,("string",6.0,250.0,"?*");
	"tlf",(500,(size_y()-370)),(Default_textbox_width,45),"",true,("string",9.0,20.0,"#*");
],commit_alta_customer_form;;

let pintar_form_Alta_Cliente = function 
	data -> run_form (data,Alta_Cliente_Form,-1),(),1;;

(*
  Recibe un formulario y un conjunto de datos de cliente,
  devuelve el conjunto de datos con el cliente modificado
*)
let rec commit_edit_cliente_form = function
	textboxlist,((datos,operations):program_data) -> let ccc = int_of_string (texto_of_textbox (textbox_by_id("ccc",textboxlist))) in
		update_customer (datos ,(ccc,
				   texto_of_textbox (textbox_by_id("nombre",textboxlist)),
				   texto_of_textbox (textbox_by_id("apellidos",textboxlist)),
				   int_of_string (texto_of_textbox (textbox_by_id("edad",textboxlist))),
				   texto_of_textbox (textbox_by_id("direccion",textboxlist)),
				   texto_of_textbox (textbox_by_id("tlf",textboxlist)),
				   ncompras_of_customer (get_customer_by_ccc (datos,ccc)),
				   nreparaciones_of_customer (get_customer_by_ccc (datos,ccc)),
				   nalquileres_of_customer (get_customer_by_ccc (datos,ccc))
				 )
		),operations;;

let Edit_Cliente_Form = [
	"ccc",(500,(size_y()-100)),(Default_textbox_width,45),"",false,("int",1.0,Infinity,"");
	"nombre",(500,(size_y()-165)),(Default_textbox_width,45),"",true,("string",1.0,Infinity,"?*");
	"apellidos",(500,(size_y()-230)),(Default_textbox_width,45),"",true,("string",1.0,Infinity,"?*");
	"edad",(500,(size_y()-295)),(Default_textbox_width,45),"",true,("int",0.0,150.0,"#*");
	"direccion",(500,(size_y()-360)),(Default_textbox_width,45),"",true,("string",6.0,250.0,"?*");
	"tlf",(500,(size_y()-425)),(Default_textbox_width,45),"",true,("string",9.0,20.0,"#*");
],commit_edit_cliente_form;;

let edit_users = function
	data,form,ccc -> if (ccc<>(-1)) then let customer = get_customer_by_ccc(customer_list_of_program_data data,ccc) in
					let filled_form = put_string_on_form (string_of_int (ccc),
										put_string_on_form (nombre_of_customer customer,
											put_string_on_form (apellidos_of_customer customer,
												put_string_on_form (string_of_int (edad_of_customer customer),
													put_string_on_form (direccion_of_customer customer,
														put_string_on_form (tlf_of_customer customer,
															form,
														5),
													4),
												3),
											2),
										1),
									0)
					in run_form(data,filled_form,-1) else data;;

let pintar_form_Edit_Cliente = function
	data -> 
	let select_user_ret = (select_user data) in 
		let ccc =  y_of(select_user_ret) in edit_users(x_of(select_user_ret),Edit_Cliente_Form,ccc),(),1;;

let rec commit_nuevo_alquiler_form = function
	textboxlist,((customers,operations):program_data) ->  let ccc = int_of_string (texto_of_textbox (textbox_by_id("usuario",textboxlist))) in
						increase_nalquileres_customer(customers,ccc),operations @ [(
							next_cop operations,
							ccc,
							Alquiler,
							current_date (),
							(int_of_string(texto_of_textbox (textbox_by_id ("dias",textboxlist))),
							float_of_string (texto_of_textbox (textbox_by_id ("importe",textboxlist))))
						)];;

let Nuevo_Alquiler_Form = [
	"usuario",(500,(size_y()-175)),(Default_textbox_width,45),"",false,("int",1.0,Infinity,"");
	"dias",(500,(size_y()-240)),(Default_textbox_width,45),"",true,("int",1.0,Infinity,"");
	"importe",(500,(size_y()-305)),(Default_textbox_width,45),"",true,("float",0.0,Infinity,"");
],commit_nuevo_alquiler_form;;

let pintar_form_Nuevo_Alquiler = function
	data ->
	begin
		let selected_user = y_of(select_user data) in
		if (selected_user <> -1) then
			let the_form = put_string_on_form(string_of_int selected_user,Nuevo_Alquiler_Form,0) in
			run_form (data,the_form,-1),(),1
		else data,(),1;
	end;;

let rec commit_nueva_reparacion_form = function
	textboxlist,((customers,operations):program_data) -> let ccc = int_of_string (texto_of_textbox (textbox_by_id("usuario",textboxlist))) in
						increase_nreparaciones_customer(customers,ccc),operations @ [(
							next_cop operations,
							ccc,
							Reparacion,
							current_date (),
							(int_of_string(texto_of_textbox (textbox_by_id ("antiguedad",textboxlist))),
							float_of_string (texto_of_textbox (textbox_by_id ("coste",textboxlist))))
						)];;

let Nueva_Reparacion_Form = [
	"usuario",(500,(size_y()-175)),(Default_textbox_width,45),"",false,("int",1.0,Infinity,"");
	"antiguedad",(500,(size_y()-240)),(Default_textbox_width,45),"",true,("int",1.0,Infinity,"");
	"coste",(500,(size_y()-305)),(Default_textbox_width,45),"",true,("float",0.0,Infinity,"");
],commit_nueva_reparacion_form;;

let pintar_form_Nueva_Reparacion = function
	data ->
	begin
		let selected_user = y_of(select_user data) in
		if (selected_user <> -1) then
			let the_form = put_string_on_form(string_of_int selected_user,Nueva_Reparacion_Form,0) in
			run_form (data,the_form,-1),(),1
		else data,(),1;
	end;;

let rec commit_nueva_venta_form = function
	textboxlist,((customers,operations):program_data) -> let ccc = int_of_string (texto_of_textbox (textbox_by_id("usuario",textboxlist))) in
						increase_ncompras_customer(customers,ccc),operations @ [(
							next_cop operations,
							ccc,
							Venta,
							current_date (),
							(int_of_string(texto_of_textbox (textbox_by_id ("unidades",textboxlist))),
							float_of_string (texto_of_textbox (textbox_by_id ("importe",textboxlist))))
						)];;

let Nueva_Venta_Form = [
	"usuario",(500,(size_y()-175)),(Default_textbox_width,45),"",false,("int",1.0,Infinity,"");
	"unidades",(500,(size_y()-240)),(Default_textbox_width,45),"",true,("int",1.0,Infinity,"");
	"importe",(500,(size_y()-305)),(Default_textbox_width,45),"",true,("float",0.0,Infinity,"");
],commit_nueva_venta_form;;

let pintar_form_Nueva_Venta = function
	data ->
	begin
		let selected_user = y_of(select_user data) in
		if (selected_user <> -1) then
			let the_form = put_string_on_form(string_of_int selected_user,Nueva_Venta_Form,0) in
			run_form (data,the_form,-1),(),1
		else data,(),1
	end;;

(**********************************************************************************************************************)
(**********************************************************************************************************************)
(********************************                                                      ********************************)
(********************************               FUNCIONES DE NAVEGACION                ********************************)
(********************************                                                      ********************************)
(**********************************************************************************************************************)
(**********************************************************************************************************************)
let volver = function
	data -> data,(),BackRetVal;;

let salir = function
	(data:program_data) -> begin
			save_data(open_out("Clientes.txt"),open_out("Operaciones.txt"),data);
			(* En este punto debería ejecutarse quit(), pero dado que esta función
			no está disponible compilando con camlc, se usa exit *)
			data,exit 1,1;
		   end;;

let Menu_Clientes = [
	("Alta",(500,(size_y()-180)),(150,45),pintar_form_Alta_Cliente);
	("Listar / Editar",(500,(size_y()-245)),(150,45),pintar_form_Edit_Cliente);
	("Volver",(500,(size_y()-310)),(150,45),volver)
   ];;

let pintar_menu_Clientes = function
	data ->
	begin
  		run_menu (Menu_Clientes,data),(),1;
	end;;

let Menu_Operaciones = [
	("Alquiler",(500,(size_y()-130)),(150,45),pintar_form_Nuevo_Alquiler);
	("Venta",(500,(size_y()-195)),(150,45),pintar_form_Nueva_Venta);
	("Reparacion",(500,(size_y()-260)),(150,45),pintar_form_Nueva_Reparacion);
	("Listar",(500,(size_y()-325)),(150,45),run_operation_grid);
	("Volver",(500,(size_y()-390)),(150,45),volver)
   ];;

let pintar_menu_Operaciones = function
	data ->
	begin
  		run_menu (Menu_Operaciones,data),(),1;
	end;;

let Menu_Principal = [
	("Clientes",(500,(size_y()-180)),(150,45),pintar_menu_Clientes);
	("Operaciones",(500,(size_y()-245)),(150,45),pintar_menu_Operaciones);
	("Salir",(500,(size_y()-310)),(150,45),salir);
   ];;


run_menu(Menu_Principal,DatosIniciales);;
