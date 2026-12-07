open OUnit2
module T = Spendwise.Transaction
module S = Spendwise.Savings

(** Fails with [message] on [Error], otherwise returns the inner value. *)
let ok = function Ok value -> value | Error message -> assert_failure message

(** Fails unless [result] is [Error _]. *)
let error result = assert_bool "expected an error" (Result.is_error result)

(** Checks two floats are within [0.000001] of each other. *)
let money expected actual =
  assert_equal
    ~cmp:(fun a b -> abs_float (a -. b) < 0.000001)
    ~printer:string_of_float expected actual(* Verifies that incorrectly formatted, impossible, and invalid leap-year dates are rejected. *)


(** Builds a savings goal with optional overrides for testing. *)
let goal ?(id = 1) ?(name = "Vacation") ?(target = 1000.) ?(deadline = None) ()
    =
  ok (S.create_goal ~id ~name ~target ~deadline)

(** Returns the goal with [id] from [goals] or fails the test. *)
let find id goals =
  match S.get_goal id goals with
  | Some value -> value
  | None -> assert_failure "missing goal"

(** Wraps [f] in an OUnit test named [name]. *)
let case name f = name >:: fun _ -> f ()

(** Checks transaction parsers on valid inputs, whitespace, and bad inputs. *)
let parser_tests =
  List.map
    (fun input ->
      (* Passes empty, whitespace-only, zero, negative, nonnumeric, NaN, infinity, and overflowing amount strings to parse_amount. Expects every invalid amount to return an error. *)
      case ("invalid amount: " ^ input) (fun () -> error (T.parse_amount input)))
    [ ""; " "; "0"; "-0"; "-5"; "abc"; "nan"; "infinity"; "-infinity"; "1e999" ]
  @ List.map
      (fun (input, expected) ->
      (* Passes " 25.50 ", "0.01", and "1000" to parse_amount. Expects 25.50, 0.01, and 1000.0, respectively, with surrounding whitespace trimmed. *)        case ("valid amount: " ^ input) (fun () ->
            money expected (ok (T.parse_amount input))))
      [ (" 25.50 ", 25.5); ("0.01", 0.01); ("1000", 1000.) ]
  @ List.map
      (fun input ->
      (* Passes incorrectly formatted dates, impossible calendar dates, and invalid leap-year dates to parse_date. Expects every invalid date to return an error. *)
        case ("invalid date: " ^ input) (fun () -> error (T.parse_date input)))
      [
        "";
        "2026-1-01";
        "2026-01-1";
        "0000-01-01";
        "2026-00-01";
        "2026-13-01";
        "2026-01-00";
        "2026-04-31";
        "1900-02-29";
        "2025-02-29";
        "2026-01-32";
        "2026/01/01";
        "2026-01-01-extra";
        "+026-01-01";
        "2026-+1-01";
        "2026-01-+1";
        "2026- 1-01";
      ]
  @ List.map
      (fun input ->
      (* Passes valid dates, including "2000-02-29" and "2024-02-29", to parse_date. Expects each returned date to match its input. *)
        case ("valid date: " ^ input) (fun () ->
            assert_equal input (ok (T.parse_date input))))
      [ "2000-02-29"; "2024-02-29"; "2026-02-28"; "2026-12-31"; "0001-01-01" ]
  @ [
      	(* Passes " 2026-11-20 " to parse_date. Expects the returned date to be "2026-11-20" after trimming whitespace. *)
      case "trim date" (fun () ->
          assert_equal "2026-11-20" (ok (T.parse_date " 2026-11-20 ")));
      (* Passes a whitespace-only description to parse_text. Expects an error because descriptions cannot be empty. *)
      case "text whitespace rejected" (fun () ->
          error (T.parse_text "Description" " \t\n"));
      (* Passes " Lunch " to parse_text. Expects the returned description to be "Lunch" after trimming whitespace. *)
      case "text trimmed" (fun () ->
          assert_equal "Lunch" (ok (T.parse_text "Description" " Lunch ")));
      (* Passes " INCOME " and " Expense " to parse_transaction_type. Expects T.Income and T.Expense after trimming whitespace and ignoring capitalization. *)
      case "type trimmed and case insensitive" (fun () ->
          assert_equal T.Income (ok (T.parse_transaction_type " INCOME "));
          assert_equal T.Expense (ok (T.parse_transaction_type " Expense ")));
      (* Passes a whitespace-only transaction type to parse_transaction_type. Expects an error because the transaction type is empty. *)
      case "empty type rejected" (fun () ->
          error (T.parse_transaction_type " "));
    ]

(** Checks goal creation, contributions, progress clamping, edits, and deletes. *)
let savings_tests =
  [
    (* Creates a $1,000 Vacation goal with ID 1 and no deadline or contributions. Expects $0 saved, $1,000 remaining, 0% progress, and incomplete status. *)
    case "new goal starts empty" (fun () ->
        let g = goal ~name:" Vacation " () in
        assert_equal 1 (S.id g);
        assert_equal "Vacation" (S.name g);
        assert_equal None (S.deadline g);
        assert_equal [] (S.contributions g);
        let p = S.progress g in
        money 0. p.saved;
        money 1000. p.remaining;
        money 0. p.percent;
        assert_bool "incomplete" (not p.complete));
  (* Creates a goal with deadline " 2024-02-29 " and expects "2024-02-29" after trimming. Also passes empty, impossible leap-day, invalid-month, and incorrectly formatted dates, expecting errors. *)
    case "deadline validated and trimmed" (fun () ->
        assert_equal (Some "2024-02-29")
          (S.deadline (goal ~deadline:(Some " 2024-02-29 ") ()));
        List.iter
          (fun date ->
            error
              (S.create_goal ~id:1 ~name:"Trip" ~target:10.
                 ~deadline:(Some date)))
          [ ""; "2025-02-29"; "2026-13-01"; "+026-01-01" ]);
(* Attempts to create goals with zero, negative, NaN, and infinite targets, IDs of 0 and -1, and a whitespace-only name. Expects every invalid goal creation to return an error. *)
    case "invalid goal fields" (fun () ->
        List.iter
          (fun target ->
            error (S.create_goal ~id:1 ~name:"Trip" ~target ~deadline:None))
          [ 0.; -1.; nan; infinity; neg_infinity ];
        List.iter
          (fun id ->
            error (S.create_goal ~id ~name:"Trip" ~target:10. ~deadline:None))
          [ 0; -1 ];
        error (S.create_goal ~id:1 ~name:" \t " ~target:10. ~deadline:None));
(* Creates a $1,000 Vacation goal and a $2,000 Laptop goal. Checks IDs, duplicate rejection, missing-goal lookup, and next ID generation. Contributes $250 to Vacation and expects $250 saved, $750 remaining, and 25% progress, while Laptop and the original Vacation goal remain unchanged. *)
    case "multiple independent goals" (fun () ->
        let a = goal () and b = goal ~id:2 ~name:"Laptop" ~target:2000. () in
        let goals = ok (S.add_goal b (ok (S.add_goal a []))) in
        assert_equal [ 1; 2 ] (List.map S.id goals);
        error (S.add_goal a goals);
        assert_equal None (S.get_goal 99 goals);
        assert_equal 3 (ok (S.next_goal_id goals));
        assert_equal 1 (ok (S.next_goal_id []));
        let updated = ok (S.contribute 1 ~amount:250. goals) in
        let p = S.progress (find 1 updated) in
        money 250. p.saved;
        money 750. p.remaining;
        money 25. p.percent;
        money 0. (S.progress (find 2 updated)).saved;
        money 0. (S.progress a).saved);
(* Contributes $250 and then $750 to a $1,000 goal. Expects contribution history [250.; 750.], $1,000 saved, $0 remaining, 100% progress, and complete status. *)
    case "contributions accumulate and complete" (fun () ->
        let goals = ok (S.contribute 1 ~amount:250. [ goal () ]) in
        let goals = ok (S.contribute 1 ~amount:750. goals) in
        let g = find 1 goals in
        assert_equal [ 250.; 750. ] (S.contributions g);
        let p = S.progress g in
        money 1000. p.saved;
        money 0. p.remaining;
        money 100. p.percent;
        assert_bool "complete" p.complete);
(* Contributes $1,250 to a $1,000 goal. Expects the actual saved amount to be $1,250, remaining to be $0, and displayed progress to be capped at 100%. *)
    case "overfunding clamps display" (fun () ->
        let goals = ok (S.contribute 1 ~amount:1250. [ goal () ]) in
        let p = S.progress (find 1 goals) in
        money 1250. p.saved;
        money 0. p.remaining;
        money 100. p.percent;
        assert_bool "complete" p.complete);
(* Attempts contributions of $0, -$1, NaN, positive infinity, and negative infinity, as well as $10 to nonexistent goal ID 99. Expects errors and the original goal to remain at $0 saved. *)
    case "invalid contributions leave original intact" (fun () ->
        let original = [ goal () ] in
        List.iter
          (fun amount -> error (S.contribute 1 ~amount original))
          [ 0.; -1.; nan; infinity; neg_infinity ];
        error (S.contribute 99 ~amount:10. original);
        money 0. (S.progress (find 1 original)).saved);
(* Contributes $90,000,000,000,000 and then attempts another $0.01. Expects the second contribution to return an error due to monetary overflow and the existing goal to remain unchanged. *)        
    case "overflow rejected" (fun () ->
        let goals =
          ok (S.contribute 1 ~amount:90_000_000_000_000. [ goal () ])
        in
        error (S.contribute 1 ~amount:0.01 goals);
        money 100. (S.progress (find 1 goals)).percent);
(* Creates a goal with a $1,000 target and contributes $250. Changes its name, lowers its target to $200, and removes its deadline. Expects its ID and contribution history to remain unchanged, with 100% progress. Then raises the target to $500 and sets a new deadline, expecting 50% progress. *)
    case "edit preserves history and can clear deadline" (fun () ->
        let g = goal ~deadline:(Some "2027-01-01") () in
        let goals = ok (S.contribute 1 ~amount:250. [ g; goal ~id:2 () ]) in
        let edited =
          ok
            (S.edit_goal 1 ~name:" New goal " ~target:200. ~deadline:None goals)
        in
        let g = find 1 edited in
        assert_equal "New goal" (S.name g);
        assert_equal 1 (S.id g);
        assert_equal None (S.deadline g);
        assert_equal [ 250. ] (S.contributions g);
        money 0. (S.progress g).remaining;
        money 100. (S.progress g).percent;
        let raised =
          ok
            (S.edit_goal 1 ~name:"New goal" ~target:500.
               ~deadline:(Some "2027-02-28") edited)
        in
        money 50. (S.progress (find 1 raised)).percent;
        money 0. (S.progress (find 2 raised)).saved);
(* Attempts to edit a goal with an empty name, a zero target, and nonexistent ID 99. Also attempts to delete nonexistent ID 99. Expects every invalid operation to return an error. *)
    case "invalid edit and missing goals" (fun () ->
        let goals = [ goal () ] in
        error (S.edit_goal 1 ~name:"" ~target:100. ~deadline:None goals);
        error (S.edit_goal 1 ~name:"Trip" ~target:0. ~deadline:None goals);
        error (S.edit_goal 99 ~name:"Trip" ~target:100. ~deadline:None goals);
        error (S.delete_goal 99 goals));
(* Creates two goals with IDs 1 and 2, deletes ID 1, and expects only ID 2 to remain. Then deletes ID 2 and expects an empty goal list. *)
    case "delete preserves other goals" (fun () ->
        let goals = ok (S.delete_goal 1 [ goal (); goal ~id:2 () ]) in
        assert_equal [ 2 ] (List.map S.id goals);
        assert_equal [] (ok (S.delete_goal 2 goals)));
(* Creates a goal with ID max_int and attempts to generate another ID. Expects an error because the next integer ID cannot be represented. *)
    case "ID exhaustion" (fun () ->
        error (S.next_goal_id [ goal ~id:max_int () ]));
(* Creates a goal with an $0.80 target and contributes $0.10 followed by $0.70. Expects exactly $0.80 saved, $0 remaining, 100% progress, and complete status. *)
    case "cent arithmetic completes exactly" (fun () ->
        let goals = ok (S.contribute 1 ~amount:0.10 [ goal ~target:0.80 () ]) in
        let goals = ok (S.contribute 1 ~amount:0.70 goals) in
        let p = S.progress (find 1 goals) in
        assert_bool "10 + 70 cents reaches 80 cents" p.complete;
        money 0.80 p.saved;
        money 0. p.remaining;
        money 100. p.percent);
(* Attempts to create a goal with a $0.001 target and contribute $1.001 to an existing goal. Expects both operations to return errors because they contain more than two decimal places. *)
    case "fractional cents rejected" (fun () ->
        error (S.create_goal ~id:1 ~name:"Trip" ~target:0.001 ~deadline:None);
        error (S.contribute 1 ~amount:1.001 [ goal () ]));
(* Creates a $1.00 goal and contributes $0.25 followed by $0.50. Expects $0.75 saved, $0.25 remaining, and 75% progress. *)
    case "fractional contributions" (fun () ->
        let goals = ok (S.contribute 1 ~amount:0.25 [ goal ~target:1. () ]) in
        let goals = ok (S.contribute 1 ~amount:0.5 goals) in
        let p = S.progress (find 1 goals) in
        money 0.75 p.saved;
        money 0.25 p.remaining;
        money 75. p.percent);
  ]

(** Checks transaction edits/deletes on budgets and keeps savings out of expenses. *)
let integration_tests =
  [
(* Creates a $100 Food budget with a $25 Lunch expense and a $500 Salary income transaction. Initially expects $25 spent. Edits the expense to $80 and expects $80 spent, $20 remaining, and an Approaching_limit warning. Deletes the expense and expects $0 spent and $100 remaining. *)
    case "summary follows transaction edits and deletion" (fun () ->
        let module B = Spendwise.Budget in
        let budget =
          ok (B.create_budget ~month:"2026-11" ~category:"Food" ~limit:100.)
        in
        let expense =
          T.create_transaction 1 25. "2026-11-20" "Lunch" "Food" T.Expense
        in
        let income =
          T.create_transaction 2 500. "2026-11-20" "Salary" "Work" T.Income
        in
        let transactions = [ expense; income ] in
        money 25. (B.summarize budget transactions).spent;
        let replacement = { expense with amount = 80. } in
        let edited = ok (T.edit_transaction 1 replacement transactions) in
        let summary = B.summarize budget edited in
        money 80. summary.spent;
        money 20. summary.remaining;
        assert_equal B.Approaching_limit summary.warning;
        let deleted = ok (T.delete_transaction 1 edited) in
        money 0. (B.summarize budget deleted).spent;
        money 100. (B.summarize budget deleted).remaining);
(* Creates a $100 Food budget with a $25 Lunch expense and a $1,000 Vacation savings goal. Contributes $250 to savings and expects $250 saved, while the budget still reports $25 spent and $75 remaining. *)
    case "savings allocation does not alter expense summaries" (fun () ->
        let module B = Spendwise.Budget in
        let budget =
          ok (B.create_budget ~month:"2026-11" ~category:"Food" ~limit:100.)
        in
        let transactions =
          [ T.create_transaction 1 25. "2026-11-20" "Lunch" "Food" T.Expense ]
        in
        let goals = ok (S.contribute 1 ~amount:250. [ goal () ]) in
        money 250. (S.progress (find 1 goals)).saved;
        money 25. (B.summarize budget transactions).spent;
        money 75. (B.summarize budget transactions).remaining);
  ]

let () =
  run_test_tt_main
    ("Mina: parser and savings"
    >::: parser_tests @ savings_tests @ integration_tests)
