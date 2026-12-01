#!/usr/bin/env python3
"""Rename Caml Light identifiers without changing comments or persisted strings."""

import re
import sys
from collections import Counter
from pathlib import Path


RENAMES = {
    # Model and persistence
    "ccc": "customer_code", "cop": "operation_code",
    "nombre": "name", "apellidos": "surname", "edad": "age",
    "direccion": "address", "direccion_red": "short_address", "tlf": "phone",
    "ncompras": "sale_count", "nalquileres": "rental_count",
    "nreparaciones": "repair_count", "noperaciones": "operation_counts",
    "dato": "item", "datos": "items", "resto": "remaining",
    "usuario": "customer", "tipo": "kind", "fecha": "date",
    "detalle": "detail", "registro": "record", "linea": "line",
    "fsalida": "output_file", "fusuarios": "customer_file",
    "foperations": "operation_file",
    "Alquiler": "Rental", "Venta": "Sale", "Reparacion": "Repair",
    "tipo_operation": "operation_type", "detalle_operation": "operation_detail",
    "string_of_tipo_operation": "string_of_operation_type",
    "tipo_operation_of_string": "operation_type_of_string",
    "tipo_operation_of_operation": "operation_type_of_operation",
    "string_of_detalle_operation": "string_of_operation_detail",
    "detalle_of_operation": "detail_of_operation",
    "fecha_of_operation": "date_of_operation",
    "ccc_of_customer": "customer_code_of_customer",
    "nombre_of_customer": "name_of_customer",
    "apellidos_of_customer": "surname_of_customer",
    "edad_of_customer": "age_of_customer",
    "direccion_of_customer": "address_of_customer",
    "tlf_of_customer": "phone_of_customer",
    "ncompras_of_customer": "sale_count_of_customer",
    "nalquileres_of_customer": "rental_count_of_customer",
    "nreparaciones_of_customer": "repair_count_of_customer",
    "current_ccc": "current_customer_code", "next_ccc": "next_customer_code",
    "get_customer_by_ccc": "get_customer_by_code",
    "customer_with_noperaciones": "customer_with_operation_counts",
    "increase_ncompras_customer": "increase_customer_sale_count",
    "increase_nalquileres_customer": "increase_customer_rental_count",
    "increase_nreparaciones_customer": "increase_customer_repair_count",
    "decrease_ncompras_customer": "decrease_customer_sale_count",
    "decrease_nalquileres_customer": "decrease_customer_rental_count",
    "decrease_nreparaciones_customer": "decrease_customer_repair_count",
    "current_cop": "current_operation_code", "next_cop": "next_operation_code",
    "cop_of_operation": "operation_code_of_operation",
    "DatosIniciales": "InitialData",
    # Collections, forms, and graphics
    "criterio": "criterion", "menor_que": "less_than",
    "partition_resto": "remaining_partition",
    "cadena": "input_text", "cadena1": "cell1", "cadena2": "cell2",
    "elemento": "element", "entero": "integer", "fallo": "failure",
    "parte_entera": "integer_part", "parte_decimal": "fractional_part",
    "texto": "text", "texto1": "line1", "texto2": "line2",
    "texto_of_button": "text_of_button", "texto_of_textbox": "text_of_textbox",
    "posicion": "position", "tamano": "size",
    "posicion_of_button": "position_of_button",
    "posicion_of_textbox": "position_of_textbox",
    "tamano_of_button": "size_of_button",
    "tamano_of_textbox": "size_of_textbox",
    "boton": "button", "botones": "buttons",
    "punto": "click_status", "formulario": "selected_form",
    "titulo": "title", "lista": "rows", "filas": "rows",
    "fila1": "row1", "fila2": "row2",
    "columna": "column", "columnas": "columns",
    "resto_fila": "remaining_cells", "resto_columnas": "remaining_columns",
    "Alta_Cliente_Form": "NewCustomerForm",
    "Edit_Cliente_Form": "EditCustomerForm",
    "Nuevo_Alquiler_Form": "NewRentalForm",
    "Nueva_Venta_Form": "NewSaleForm",
    "Nueva_Reparacion_Form": "NewRepairForm",
    "commit_alta_customer_form": "commit_new_customer_form",
    "commit_edit_cliente_form": "commit_edit_customer_form",
    "commit_nuevo_alquiler_form": "commit_new_rental_form",
    "commit_nueva_venta_form": "commit_new_sale_form",
    "commit_nueva_reparacion_form": "commit_new_repair_form",
    "pintar_form_Alta_Cliente": "show_new_customer_form",
    "pintar_form_Edit_Cliente": "show_edit_customer_form",
    "pintar_form_Nuevo_Alquiler": "show_new_rental_form",
    "pintar_form_Nueva_Venta": "show_new_sale_form",
    "pintar_form_Nueva_Reparacion": "show_new_repair_form",
    "Menu_Clientes": "CustomerMenu", "Menu_Operaciones": "OperationMenu",
    "Menu_Principal": "MainMenu",
    "pintar_menu_Clientes": "show_customer_menu",
    "pintar_menu_Operaciones": "show_operation_menu",
    "volver": "go_back", "salir": "exit_program",
}

IDENTIFIER = re.compile(r"[A-Za-z_][A-Za-z0-9_']*")


def rename(source):
    """Return renamed source and the identifiers replaced in code positions."""
    output = []
    replaced = set()
    index = 0
    while index < len(source):
        start = index
        if source.startswith("(*", index):
            depth = 1
            index += 2
            while depth and index < len(source):
                if source.startswith("(*", index):
                    depth += 1
                    index += 2
                elif source.startswith("*)", index):
                    depth -= 1
                    index += 2
                else:
                    index += 1
            if depth:
                raise ValueError("Unclosed comment")
        elif source[index] in ('"', '`'):
            delimiter = source[index]
            index += 1
            while index < len(source):
                if source[index] == "\\":
                    index += 2
                elif source[index] == delimiter:
                    index += 1
                    break
                else:
                    index += 1
            else:
                raise ValueError("Unclosed literal")
        else:
            match = IDENTIFIER.match(source, index)
            if match:
                old = match.group()
                new = RENAMES.get(old, old)
                output.append(new)
                if new != old:
                    replaced.add(old)
                index = match.end()
                continue
            index += 1
        output.append(source[start:index])
    return "".join(output), replaced


if __name__ == "__main__":
    path = Path(sys.argv[1])
    before = path.read_text()
    after, replaced = rename(before)
    duplicates = {name for name, count in Counter(RENAMES.values()).items() if count > 1}
    if duplicates != {"rows"}:
        raise ValueError("Rename targets must be unique except for lista/filas")
    path.write_text(after)
    print(f"Renamed {len(replaced)} identifiers in {path}")
