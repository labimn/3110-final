(** Represents a time period used for financial analysis. *)
type period =
  | Weekly
  | Monthly
  | Yearly

(** Represents an overview of income, expenses, and remaining balance. *)
type overview = {
  total_income : float;
  total_expenses : float;
  remaining_balance : float;
}

(** Represents the expense amount and percentage for a category. *)
type category_breakdown = {
  category : string;
  amount : float;
  percentage : float;
}

(** Represents a financial summary for a given period, including
    an overview and a breakdown of expenses by category. *)
type period_summary = {
  period : period;
  label : string;
  overview : overview;
  expenses_by_category : category_breakdown list;
}

(** [compute_overview transactions] calculates the total income,
    total expenses, and remaining balance from [transactions]. *)
val compute_overview : Transaction.transaction list -> overview

(** [filter_by_period period ~anchor_date transactions] returns the
    transactions matching [period] around [anchor_date].
    Returns an error if [anchor_date] is not a valid date. *)
val filter_by_period :
  period -> anchor_date:string -> Transaction.transaction list ->
  (Transaction.transaction list, string) result

(** [summarize_period period ~anchor_date transactions] returns a
    financial summary for [period] around [anchor_date], including
    income, expenses, remaining balance, and expenses by category.
    Returns an error if [anchor_date] is not a valid date. *)
val summarize_period :
  period -> anchor_date:string -> Transaction.transaction list ->
  (period_summary, string) result

(** [expense_breakdown transactions] calculates the total expense
    amount and percentage for each category in [transactions]. *)
val expense_breakdown :
  Transaction.transaction list -> category_breakdown list

(** [monthly_spending_trend transactions] groups expense totals
    by month and returns a list of (month, amount) pairs.
    Each month is represented as a YYYY-MM string. *)
val monthly_spending_trend :
  Transaction.transaction list -> (string * float) list

(** [budget_overview ~month budgets transactions] summarizes
    budget usage for each budget during the specified month.
    Returns a list of (budget name, budget summary) pairs. *)
val budget_overview :
  month:string -> Budget.budget list -> Transaction.transaction list ->
  (string * Budget.summary) list
