# Ubiquitous language

## Entities

| Term | Meaning |
|---|---|
| customer | A person who buys, rents, or repairs a bike. |
| customer_code | The integer that identifies a customer. The program assigns it as the highest existing code plus one. |
| operation | One rental, one sale, or one repair. |
| operation_kind | The type of an operation together with its two numbers: a rental carries days and amount, a sale carries units and amount, and a repair carries age and cost. |
| date | A calendar day. The program validates the day against the month, including the leap-year rules. |
| operation_code | The integer that identifies an operation. Same rule as the customer code. |
| rental | An operation where a customer rents a bike for a number of days. |
| sale | An operation where a customer buys a number of units. |
| repair | An operation where a customer repairs a bike. |
| detail | The two numbers of an operation kind. Their meaning depends on the kind. |
| program_data | The whole state of the application: the customer list and the operation list. |
| counters | Three counts of a customer's sales, rentals, and repairs, calculated from operations. |
| operation_date | The local calendar date on which the program records an operation. |

## Detail values

| Operation type | First value | Second value |
|---|---|---|
| rental | days | amount |
| sale | units | amount |
| repair | age | cost |
