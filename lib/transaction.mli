
type transaction_type =
  | Income
  | Expense

type transaction = {
  id : int;
  amount : float;
  date : string;
  description : string;
  category : string;
  transaction_type : transaction_type;
}

(** [parse_amount s] converts [s] into a float amount.
    Returns an error if [s] is not a valid amount. *)
val parse_amount : string -> (float, string) result

(** [parse_transaction_type s] converts [s] into [Income] or [Expense].
    Returns an error if [s] does not represent a valid transaction type. *)
val parse_transaction_type :
  string -> (transaction_type, string) result

val parse_text : string -> string -> (string, string) result

(** [parse_date s] validates and parses a date string.
    Returns an error if [s] is not a valid date. *)
val parse_date : string -> (string, string) result

(** [create_transaction id amount date description category transaction_type]
    creates a transaction using the provided field values. *)
val create_transaction :
  int -> float -> string -> string -> string ->
  transaction_type -> transaction

(** [add_transaction transaction transactions] adds [transaction] to
    [transactions]. Returns an error if the transaction cannot be added. *)
val add_transaction :
  transaction -> transaction list ->
  (transaction list, string) result

(** [get_transaction id transactions] returns the transaction with
    identifier [id], or [None] if no matching transaction exists. *)
val get_transaction :
  int -> transaction list -> transaction option


val get_transactions : transaction list -> transaction list

(** [edit_transaction id updated transactions] replaces the transaction
    with identifier [id] with [updated]. Returns an error if the
    transaction cannot be edited. *)
val edit_transaction :
  int -> transaction -> transaction list ->
  (transaction list, string) result

(** [delete_transaction id transactions] removes the transaction with
    identifier [id]. Returns an error if the transaction cannot be deleted. *)
val delete_transaction :
  int -> transaction list ->
  (transaction list, string) result

val filter_by_date :
  string -> transaction list -> transaction list

val filter_by_category :
  string -> transaction list -> transaction list

val filter_by_type :
  transaction_type -> transaction list -> transaction list

(** [filter_transactions ?date ?category ?transaction_type transactions]
    returns transactions matching the supplied filters. Any omitted
    optional filter is ignored. *)
val filter_transactions :
  ?date:string ->
  ?category:string ->
  ?transaction_type:transaction_type ->
  transaction list -> transaction list

(** [search_transactions query transactions] returns transactions whose
    searchable text matches [query]. *)
val search_transactions :
  string -> transaction list -> transaction list

(** [next_transaction_id transactions] returns the next available
    transaction identifier based on the existing transactions. *)
val next_transaction_id : transaction list -> int