open Spendwise.Transaction

(** Unwraps [Ok value] or raises [Failure message]. *)
let expect_ok = function
  | Ok value -> value
  | Error message -> failwith message

(** Builds a transaction on ["2026-11-20"] with the given fields. *)
let sample_transaction id amount description category typ =
  create_transaction id amount "2026-11-20"
    description category typ

(** Creates a Groceries expense transaction with ID 1 and adds it to an empty transaction list. Checks that the transaction is successfully added and that the list contains exactly one transaction. Attempts to add the same transaction again and expects an error because duplicate transaction IDs are not allowed. *)
let test_add_transaction () =
  let t1 = sample_transaction 1 25.50 "Groceries" "Food" Expense in
  let transactions = expect_ok (add_transaction t1 []) in
  assert (List.length transactions = 1);
  assert (Result.is_error (add_transaction t1 transactions))

(** Creates a Groceries expense and a Salary income transaction. Checks that get_transactions returns both transactions, that get_transaction successfully finds the transaction with ID 1, and that searching for nonexistent ID 3 returns None. *)
let test_view_transactions () =
  let t1 = sample_transaction 1 25.50 "Groceries" "Food" Expense in
  let t2 = sample_transaction 2 100. "Salary" "Work" Income in
  let transactions = [t1; t2] in
  assert (List.length (get_transactions transactions) = 2);
  assert (get_transaction 1 transactions = Some t1);
  assert (get_transaction 3 transactions = None)

(** Creates a Groceries expense with ID 1 and edits it to have an amount of $40 and the description "Weekly groceries". Checks that editing preserves the transaction ID, updates the amount, and keeps the list length at one. Also attempts to edit nonexistent ID 99 and expects an error. *)
let test_edit_transaction () =
  let t1 = sample_transaction 1 25.50 "Groceries" "Food" Expense in
  let updated =
    sample_transaction 1 40. "Weekly groceries" "Food" Expense
  in
  let transactions = [t1] in
  let result = expect_ok (edit_transaction 1 updated transactions) in
  assert (List.length result = 1);
  assert ((List.hd result).amount = 40.);
  assert ((List.hd result).id = 1);
  assert (Result.is_error (edit_transaction 99 updated transactions))

(** Creates a Groceries expense and a Salary income transaction. Deletes the transaction with ID 1 and checks that only one transaction remains and that ID 1 can no longer be found. Attempts to delete nonexistent ID 99 and expects an error. *)
let test_delete_transaction () =
  let t1 = sample_transaction 1 25.50 "Groceries" "Food" Expense in
  let t2 = sample_transaction 2 100. "Salary" "Work" Income in
  let transactions = [t1; t2] in
  let result = expect_ok (delete_transaction 1 transactions) in
  assert (List.length result = 1);
  assert (get_transaction 1 result = None);
  assert (Result.is_error (delete_transaction 99 transactions))

(** Creates three transactions with different dates, categories, and transaction types. Tests filtering by date, category, and type individually, checking that the correct number of transactions is returned. Also tests combined filters, verifying that filtering for Food expenses returns two transactions and filtering for Food transactions on November 20 returns one transaction. *)
let test_filters () =
  let t1 = sample_transaction 1 25.50 "Groceries" "Food" Expense in
  let t2 = sample_transaction 2 100. "Salary" "Work" Income in
  let t3 = create_transaction 3 15. "2026-11-19"
      "Lunch" "Food" Expense in
  let transactions = [t1; t2; t3] in

  assert (List.length (filter_by_date "2026-11-20" transactions) = 2);
  assert (List.length (filter_by_category "Food" transactions) = 2);
  assert (List.length (filter_by_type Income transactions) = 1);
  assert (List.length (filter_by_type Expense transactions) = 2);

  let combined =
    filter_transactions ~category:"Food" ~transaction_type:Expense
      transactions
  in
  assert (List.length combined = 2);

  let dated =
    filter_transactions ~date:"2026-11-20" ~category:"Food"
      transactions
  in
  assert (List.length dated = 1)

(** Creates a Groceries expense and a Monthly salary income transaction. Tests description searching with lowercase, partial, and uppercase search terms. Checks that "grocer" and "SALARY" each return one matching transaction, that "grocery" returns no matches because it does not match the stored description, and that an empty search returns both transactions. *)
let test_search_transactions () =
  let t1 = sample_transaction 1 25.50 "Groceries" "Food" Expense in
  let t2 = sample_transaction 2 100. "Monthly salary" "Work" Income in
  let transactions = [t1; t2] in

  assert (List.length (search_transactions "grocery" transactions) = 0);
  assert (List.length (search_transactions "grocer" transactions) = 1);
  assert (List.length (search_transactions "SALARY" transactions) = 1);
  assert (List.length (search_transactions "" transactions) = 2)

(** Tests the transaction input parsers with both valid and invalid values. Checks that a valid amount is parsed correctly and that negative and nonnumeric amounts are rejected. Checks that income and expense transaction types are recognized while an invalid type is rejected. Also checks that valid descriptions are accepted, empty descriptions are rejected, valid leap-year dates are accepted, and impossible leap-year dates are rejected. *)
let test_parsing () =
  assert (parse_amount "25.50" = Ok 25.50);
  assert (Result.is_error (parse_amount "-5"));
  assert (Result.is_error (parse_amount "abc"));
  assert (parse_transaction_type "income" = Ok Income);
  assert (parse_transaction_type "expense" = Ok Expense);
  assert (Result.is_error (parse_transaction_type "invalid"));
  assert (parse_text "Description" "Groceries" = Ok "Groceries");
  assert (Result.is_error (parse_text "Description" ""));
  assert (parse_date "2024-02-29" = Ok "2024-02-29");
  assert (Result.is_error (parse_date "2025-02-29"))

(** Tests next_transaction_id with an empty list, a list containing ID 1, and a list containing IDs 1 and 3. Expects the next available IDs to be 1, 2, and 4, respectively, based on the highest existing transaction ID. *)
let test_next_transaction_id () =
  let t1 = sample_transaction 1 25.50 "Groceries" "Food" Expense in
  let t2 = sample_transaction 3 100. "Salary" "Work" Income in

  assert (next_transaction_id [] = 1);
  assert (next_transaction_id [t1] = 2);
  assert (next_transaction_id [t1; t2] = 4)

module Budget = Spendwise.Budget

(** Builds a 2026-11 Food budget with [limit]. *)
let november_food_budget limit =
  expect_ok (Budget.create_budget ~month:"2026-11" ~category:"Food" ~limit)

	(** Creates a November 2026 Food budget with a $100 limit. Checks that the month, category, and limit getters return the expected values. Then attempts to create budgets with an invalid month, a whitespace-only category, and a zero limit. Expects all invalid budget creations to return errors. *)
let test_budget_validation () =
  let budget = november_food_budget 100. in
  assert (Budget.month budget = "2026-11");
  assert (Budget.category budget = "Food");
  assert (Budget.limit budget = 100.);
  assert (Result.is_error
    (Budget.create_budget ~month:"2026-13" ~category:"Food" ~limit:100.));
  assert (Result.is_error
    (Budget.create_budget ~month:"2026-11" ~category:"  " ~limit:100.));
  assert (Result.is_error
    (Budget.create_budget ~month:"2026-11" ~category:"Food" ~limit:0.))

	(** Creates and adds a November 2026 Food budget, then checks that it can be retrieved using a lowercase category name. Attempts to add another budget for the same month and category with different capitalization and expects a duplicate error. Adds a December Food budget and a November Transport budget, then checks that all three budgets are stored and can be retrieved using their respective month and category combinations. *)
let test_add_and_get_budgets () =
  let november_food = november_food_budget 100. in
  let budgets = expect_ok (Budget.add_budget november_food []) in
  assert (Budget.get_budget ~month:"2026-11" ~category:"food" budgets
    = Some november_food);

  let duplicate =
    expect_ok (Budget.create_budget ~month:"2026-11" ~category:"food" ~limit:150.)
  in
  assert (Result.is_error (Budget.add_budget duplicate budgets));

  let december_food =
    expect_ok (Budget.create_budget ~month:"2026-12" ~category:"Food" ~limit:100.)
  in
  let november_transport =
    expect_ok (Budget.create_budget
      ~month:"2026-11" ~category:"Transport" ~limit:75.)
  in
  let budgets = expect_ok (Budget.add_budget december_food budgets) in
  let budgets = expect_ok (Budget.add_budget november_transport budgets) in
  assert (List.length budgets = 3);
  assert (Budget.get_budget ~month:"2026-12" ~category:"Food" budgets
    = Some december_food);
  assert (Budget.get_budget ~month:"2026-11" ~category:"Transport" budgets
    = Some november_transport)

(** Creates November Food and Transport budgets, then edits the Food budget limit from $100 to $150. Checks that the updated budget can be retrieved and that editing with a conflicting budget or a nonexistent month returns an error. Deletes the Food budget and checks that only the Transport budget remains. Finally, attempts to delete the already deleted Food budget and expects an error. *)
let test_edit_and_delete_budget () =
  let food = november_food_budget 100. in
  let transport =
    expect_ok (Budget.create_budget
      ~month:"2026-11" ~category:"Transport" ~limit:75.)
  in
  let updated_food = november_food_budget 150. in
  let budgets =
    expect_ok (Budget.edit_budget ~month:"2026-11" ~category:"food"
      updated_food [food; transport])
  in
  assert (Budget.get_budget ~month:"2026-11" ~category:"Food" budgets
    = Some updated_food);
  assert (Result.is_error
    (Budget.edit_budget ~month:"2026-11" ~category:"Food" transport budgets));
  assert (Result.is_error
    (Budget.edit_budget ~month:"2026-12" ~category:"Food" updated_food budgets));

  let remaining =
    expect_ok (Budget.delete_budget ~month:"2026-11" ~category:"food" budgets)
  in
  assert (remaining = [transport]);
  assert (Budget.get_budget ~month:"2026-11" ~category:"Food" remaining = None);
  assert (Result.is_error
    (Budget.delete_budget ~month:"2026-11" ~category:"Food" remaining))

	(** Creates a November 2026 Food budget with a $100 limit and five transactions with different dates, categories, and types. Checks that only November Food expenses are included in the budget summary. Excludes income transactions, expenses from December, and expenses in other categories. Expects $50 spent, $50 remaining, and a Below_threshold warning. *)
let test_budget_summary () =
  let budget = november_food_budget 100. in
  let transactions = [
    sample_transaction 1 25. "Groceries" "food" Expense;
    create_transaction 2 25. "2026-11-01" "Lunch" "Food" Expense;
    sample_transaction 3 30. "Income" "Food" Income;
    create_transaction 4 25. "2026-12-01" "Groceries" "Food" Expense;
    sample_transaction 5 20. "Bus pass" "Transport" Expense;
  ] in
  let summary = Budget.summarize budget transactions in
  assert (summary.spent = 50.);
  assert (summary.remaining = 50.);
  assert (summary.warning = Budget.Below_threshold)


(** Tests budget summaries with no expenses and with spending at different percentages of a $100 limit. Checks that an empty budget and spending of $79.99 produce Below_threshold, spending of $80 produces Approaching_limit, spending of $100 produces At_limit, and spending of $110 produces Over_limit. Also checks that overspending results in a remaining balance of -$10. *)
let test_budget_warnings () =
  let budget = november_food_budget 100. in
  let summarize_expense amount =
    Budget.summarize budget
      [sample_transaction 1 amount "Groceries" "Food" Expense]
  in
  let empty = Budget.summarize budget [] in
  assert (empty.spent = 0.);
  assert (empty.remaining = 100.);
  assert (empty.warning = Budget.Below_threshold);
  assert ((summarize_expense 79.99).warning = Budget.Below_threshold);
  assert ((summarize_expense 80.).warning = Budget.Approaching_limit);
  assert ((summarize_expense 100.).warning = Budget.At_limit);
  let over = summarize_expense 110. in
  assert (over.warning = Budget.Over_limit);
  assert (over.remaining = -10.)


module Analytics = Spendwise.Analytics

(** Creates one $500 income transaction and two expense transactions of $120 and $30. Checks that compute_overview calculates total income of $500, total expenses of $150, and a remaining balance of $350. Also checks that an empty transaction list produces zero income, zero expenses, and a zero remaining balance. *)
let test_analytics_overview () =
  let t1 = sample_transaction 1 500. "Paycheck" "Income" Income in
  let t2 = sample_transaction 2 120. "Groceries" "Food" Expense in
  let t3 = sample_transaction 3 30. "Coffee" "Food" Expense in
  let ov = Analytics.compute_overview [t1; t2; t3] in
  assert (ov.total_income = 500.);
  assert (ov.total_expenses = 150.);
  assert (ov.remaining_balance = 350.);
  let empty_ov = Analytics.compute_overview [] in
  assert (empty_ov.total_income = 0.);
  assert (empty_ov.total_expenses = 0.);
  assert (empty_ov.remaining_balance = 0.)

(** Creates transactions on November 14, November 20, October 31, and November 20 of the previous year. Tests weekly, monthly, and yearly filtering using November 20, 2026 as the anchor date. Expects two weekly transactions, two monthly transactions, and three yearly transactions. Also checks that an invalid anchor date returns an error. *)
let test_analytics_periods () =
  let t_in_week = create_transaction 1 20. "2026-11-14" "Snack" "Food" Expense in
  let t_on_anchor = create_transaction 2 40. "2026-11-20" "Dinner" "Food" Expense in
  let t_old_month = create_transaction 3 100. "2026-10-31" "Rent" "Housing" Expense in
  let t_prev_year = create_transaction 4 200. "2025-11-20" "Trip" "Travel" Expense in
  let txs = [t_in_week; t_on_anchor; t_old_month; t_prev_year] in

  let weekly =
    expect_ok (Analytics.filter_by_period Analytics.Weekly ~anchor_date:"2026-11-20" txs)
  in
  assert (List.length weekly = 2);

  let monthly =
    expect_ok (Analytics.filter_by_period Analytics.Monthly ~anchor_date:"2026-11-20" txs)
  in
  assert (List.length monthly = 2);

  let yearly =
    expect_ok (Analytics.filter_by_period Analytics.Yearly ~anchor_date:"2026-11-20" txs)
  in
  assert (List.length yearly = 3);
  assert (Result.is_error
    (Analytics.filter_by_period Analytics.Monthly ~anchor_date:"bad-date" txs))


(** Creates Food, Transport, Work income, and Education expense transactions across October and November 2026. Checks that expense_breakdown excludes income, returns two expense categories, and ranks Food first with $75 representing 75% of expenses. Also checks that monthly_spending_trend groups expenses by month and returns $50 for October and $100 for November. *)
let test_analytics_breakdown_and_trend () =
  let t1 = create_transaction 1 75. "2026-11-05" "Groceries" "Food" Expense in
  let t2 = create_transaction 2 25. "2026-11-10" "Metro" "Transport" Expense in
  let t3 = create_transaction 3 500. "2026-11-01" "Bonus" "Work" Income in
  let t4 = create_transaction 4 50. "2026-10-15" "Books" "Education" Expense in
  let txs = [t1; t2; t3; t4] in

  let breakdown = Analytics.expense_breakdown [t1; t2; t3] in
  assert (List.length breakdown = 2);
  let top = List.hd breakdown in
  assert (top.category = "food");
  assert (top.amount = 75.);
  assert (abs_float (top.percentage -. 75.) < 0.001);

  let trend = Analytics.monthly_spending_trend txs in
  assert (trend = [("2026-10", 50.); ("2026-11", 100.)])

(** Creates a $90 Food expense and November and December Food budgets. Tests summarize_period for November 2026, checking that the summary label is "2026-11" and total expenses equal $90. Then tests budget_overview for November and checks that only the November budget is included and that its warning is Approaching_limit because $90 has been spent against a $100 limit. *)
let test_analytics_summary_and_budgets () =
  let t1 = sample_transaction 1 90. "Groceries" "Food" Expense in
  let b1 = november_food_budget 100. in
  let b2 =
    expect_ok (Budget.create_budget ~month:"2026-12" ~category:"Food" ~limit:100.)
  in
  let summary =
    expect_ok (Analytics.summarize_period Analytics.Monthly ~anchor_date:"2026-11-20" [t1])
  in
  assert (summary.label = "2026-11");
  assert (summary.overview.total_expenses = 90.);

  let budgets = Analytics.budget_overview ~month:"2026-11" [b1; b2] [t1] in
  assert (List.length budgets = 1);
  let (cat, b_sum) = List.hd budgets in
  assert (cat = "Food");
  assert (b_sum.warning = Budget.Approaching_limit)

let () =
  test_add_transaction ();
  test_view_transactions ();
  test_edit_transaction ();
  test_delete_transaction ();
  test_filters ();
  test_search_transactions ();
  test_parsing ();
  test_next_transaction_id ();
  test_budget_validation ();
  test_add_and_get_budgets ();
  test_edit_and_delete_budget ();
  test_budget_summary ();
  test_budget_warnings ();
  test_analytics_overview ();
  test_analytics_periods ();
  test_analytics_breakdown_and_trend ();
  test_analytics_summary_and_budgets ();
  print_endline "All SpendWise transaction tests passed"
