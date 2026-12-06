
open Js_of_ocaml
module S = Spendwise.Savings
module T = Spendwise.Transaction
module B = Spendwise.Budget
module A = Spendwise.Analytics

let document = Dom_html.document
let goals = ref []
let transactions = ref []
let budgets = ref []
let editing = ref None
let editing_tx = ref None
let profile_id = ref None
let profiles_key = "spendwise-profiles"
let profiles = ref []

let storage_file = "spendwise-goals.swg"

let storage =
  Js.Optdef.get Dom_html.window##.localStorage (fun () ->
      failwith "Browser localStorage is unavailable")

let storage_key key profile_id =
  if profile_id = "default" then key else key ^ ":" ^ profile_id

let profile_storage_id name = String.lowercase_ascii (String.trim name)

let load_file key profile_id =
  let saved = storage##getItem (Js.string (storage_key key profile_id)) in
  if Js.Opt.test saved then
    Js.to_string (Js.Opt.get saved (fun () -> Js.string ""))
  else ""

let save_file key profile_id content =
  storage##setItem (Js.string (storage_key key profile_id)) (Js.string content)

let get_current_profile () =
  match !profile_id with
  | Some id -> id
  | None -> failwith "No profile is open"

let save_current_profile content =
  save_file storage_file (get_current_profile ()) content

let load_profiles () =
  let saved = storage##getItem (Js.string profiles_key) in
  if Js.Opt.test saved then
    Js.to_string (Js.Opt.get saved (fun () -> Js.string ""))
    |> String.split_on_char '\n'
    |> List.map String.trim
    |> List.filter (fun name -> name <> "")
  else []

let save_profiles names =
  storage##setItem (Js.string profiles_key)
    (Js.string (String.concat "\n" names))

let element id = Dom_html.getElementById id

let input id =
  Js.Opt.get
    (Dom_html.CoerceTo.input (element id))
    (fun () -> failwith ("Missing input: " ^ id))

let select id =
  Js.Opt.get
    (Dom_html.CoerceTo.select (element id))
    (fun () -> failwith ("Missing select: " ^ id))

let value id = Js.to_string (input id)##.value

let select_value id = Js.to_string (select id)##.value

let set_value id value = (input id)##.value := Js.string value

let text node value = node##.textContent := Js.some (Js.string value)

let append parent child = Dom.appendChild parent child

let node tag content =
  let result = document##createElement (Js.string tag) in
  text result content;
  result

let message value = text (element "message") value

let click button callback =
  button##.onclick :=
    Dom_html.handler (fun _ ->
        callback ();
        Js._false)

let button ?(cls = "btn btn-primary") label callback =
  let result = Dom_html.createButton document in
  result##setAttribute (Js.string "type") (Js.string "button");
  result##.className := Js.string cls;
  text result label;
  click result callback;
  result

let money amount = Printf.sprintf "$%.2f" amount

let current_period () =
  match select_value "analytics-period" with
  | "weekly" -> A.Weekly
  | "yearly" -> A.Yearly
  | _ -> A.Monthly

let warning_badge = function
  | B.Below_threshold -> ("On track", "pill-warning pill-ontrack")
  | B.Approaching_limit -> ("Approaching limit (80%+)", "pill-warning pill-approaching")
  | B.At_limit -> ("At limit", "pill-warning pill-over")
  | B.Over_limit -> ("Over limit", "pill-warning pill-over")

(** [render_dashboard ()] updates the dashboard with financial summaries,
    category spending breakdowns, monthly spending trends, and budget statuses
    for the selected reporting period. *)
let render_dashboard () =
  let period = current_period () in
  let raw_anchor = value "analytics-anchor" in
  let anchor = if raw_anchor = "" then "2026-11-20" else raw_anchor in
  let ov_box = element "analytics-overview" in
  let bd_box = element "analytics-breakdown" in
  let tr_box = element "analytics-trend" in
  let bg_box = element "analytics-budgets" in
  text ov_box "";
  text bd_box "";
  text tr_box "";
  text bg_box "";
  match A.summarize_period period ~anchor_date:anchor !transactions with
  | Error err -> append ov_box (node "p" ("Analytics note: " ^ err))
  | Ok summary ->
      let o = summary.overview in
      append ov_box (node "h3" ("Summary (" ^ summary.label ^ ")"));

      let stat_grid = node "div" "" in
      stat_grid##.className := Js.string "stat-grid";

      let make_stat title amt cls =
        let card = node "div" "" in
        card##.className := Js.string ("stat-card " ^ cls);
        let lbl = node "div" title in
        lbl##.className := Js.string "stat-label";
        let val_node = node "div" (money amt) in
        val_node##.className := Js.string "stat-value";
        append card lbl;
        append card val_node;
        card
      in

      append stat_grid (make_stat "Total Income" o.total_income "income");
      append stat_grid (make_stat "Total Expenses" o.total_expenses "expense");
      append stat_grid (make_stat "Net Balance" o.remaining_balance "balance");
      append ov_box stat_grid;

      append bd_box (node "h3" "Spending by Category");
      if summary.expenses_by_category = [] then
        append bd_box (node "p" "No expenses logged for this period.")
      else
        List.iter
          (fun (item : A.category_breakdown) ->
            let row = node "div" "" in
            row##.className := Js.string "category-row";
            let meta = node "div" "" in
            meta##.className := Js.string "category-meta";
            append meta (node "span" item.category);
            append meta
              (node "span"
                 (Printf.sprintf "%s (%.1f%%)" (money item.amount)
                    item.percentage));
            append row meta;
            let bar = node "progress" "" in
            bar##setAttribute (Js.string "max") (Js.string "100");
            bar##setAttribute (Js.string "value")
              (Js.string (string_of_float item.percentage));
            append row bar;
            append bd_box row)
          summary.expenses_by_category;

      append tr_box (node "h3" "Monthly Spending Trend");
      let trend = A.monthly_spending_trend !transactions in
      if trend = [] then
        append tr_box (node "p" "No transaction history yet.")
      else
        List.iter
          (fun (ym, amt) ->
            let pill = node "div" "" in
            pill##.className := Js.string "trend-pill";
            append pill (node "strong" ym);
            append pill (node "span" (money amt));
            append tr_box pill)
          trend;

      let month_str =
        if String.length anchor >= 7 then String.sub anchor 0 7 else "2026-11"
      in
      append bg_box (node "h3" ("Monthly Budget Status (" ^ month_str ^ ")"));
      let b_items = A.budget_overview ~month:month_str !budgets !transactions in
      if b_items = [] then
        append bg_box (node "p" "No category budgets set for this month.")
      else
        List.iter
          (fun (cat, (bs : B.summary)) ->
            let item = node "div" "" in
            item##.className := Js.string "budget-item";
            let left =
              node "span"
                (cat ^ ": Spent " ^ money bs.spent ^ " · Remaining "
               ^ money bs.remaining)
            in
            let label_txt, badge_cls = warning_badge bs.warning in
            let right = node "span" label_txt in
            right##.className := Js.string badge_cls;
            append item left;
            append item right;
            append bg_box item)
          b_items

(** [render_transactions ()] displays transactions matching the current
    search query and filters, with options to edit or delete them. *)let reset_transaction_edit () =
  editing_tx := None;
  text (element "tx-submit") "Add Transaction";
  (element "tx-cancel-edit")##setAttribute
    (Js.string "hidden") (Js.string "")

(* Display transactions after applying the search and filters. *)
let rec render_transactions () =
  let container = element "transaction-list" in
  text container "";

  let search_query = String.trim (value "transaction-search") in
  let category = String.trim (value "transaction-category-filter") in
  let date = String.trim (value "transaction-date-filter") in

  let transaction_type =
    match select_value "transaction-type-filter" with
    | "income" -> Some T.Income
    | "expense" -> Some T.Expense
    | _ -> None
  in

  let category_filter =
    if category = "" then None else Some category
  in

  let date_filter =
    if date = "" then None else Some date
  in

  let filtered =
    T.filter_transactions
      ?date:date_filter
      ?category:category_filter
      ?transaction_type
      !transactions
    |> T.search_transactions search_query
  in

  if filtered = [] then
    append container (node "p" "No transactions match your search or filters.")
  else
    List.iter
      (fun (tx : T.transaction) ->
        let card = node "article" "" in
        card##.className := Js.string "transaction-item";

        let heading = node "div" "" in
        heading##.className := Js.string "transaction-heading";

        append heading (node "h3" tx.description);

        let type_label, type_class =
          match tx.transaction_type with
          | T.Income -> ("Income", "transaction-income")
          | T.Expense -> ("Expense", "transaction-expense")
        in

        let badge = node "span" type_label in
        badge##.className := Js.string type_class;
        append heading badge;
        append card heading;

        let amount_text =
          match tx.transaction_type with
          | T.Income -> "+" ^ money tx.amount
          | T.Expense -> "-" ^ money tx.amount
        in

        let details = node "div" "" in
        details##.className := Js.string "transaction-details";
        append details (node "span" tx.date);
        append details (node "span" tx.category);
        append details (node "strong" amount_text);
        append card details;

        let actions = node "div" "" in
        actions##.className := Js.string "transaction-actions";

        append actions
          (button ~cls:"btn btn-outline btn-sm" "Edit" (fun () ->
               editing_tx := Some tx.id;
               set_value "tx-amount" (Printf.sprintf "%.2f" tx.amount);
               set_value "tx-date" tx.date;
               set_value "tx-category" tx.category;
               set_value "tx-desc" tx.description;
               (select "tx-type")##.value :=
                 Js.string
                   (match tx.transaction_type with
                   | T.Income -> "income"
                   | T.Expense -> "expense");
               text (element "tx-submit") "Save Changes";
               (element "tx-cancel-edit")##removeAttribute
                 (Js.string "hidden");
               (input "tx-amount")##focus;
               message "Editing transaction. Update the fields and save."));

        append actions
          (button ~cls:"btn btn-outline btn-sm" "Delete" (fun () ->
               if
                 Js.to_bool
                   (Dom_html.window##confirm
                      (Js.string
                         ("Delete transaction '" ^ tx.description ^ "'?")))
               then
                 match T.delete_transaction tx.id !transactions with
                 | Error err -> message err
                 | Ok updated ->
                     transactions := updated;
                     (match !editing_tx with
                     | Some id when id = tx.id ->
                         reset_transaction_edit ()
                     | _ -> ());
                     (* Update the dashboard and list directly. *)
                     render_dashboard ();
                     render_transactions ();
                     message "Transaction deleted successfully."));

        append card actions;
        append container card)
      filtered

let reset_form () =
  editing := None;
  List.iter
    (fun id -> set_value id "")
    [ "goal-name"; "goal-target"; "goal-deadline" ];
  text (element "save-goal") "Create Goal";
  (element "cancel-edit")##setAttribute (Js.string "hidden") (Js.string "")

let rec apply result =
  match result with
  | Error error -> message error
  | Ok updated ->
      goals := updated;
      message "Changes saved.";
      render ()

and render () =
  render_dashboard ();
  render_transactions ();

  let container = element "goals" in
  text container "";
  if !goals = [] then
    append container
      (node "p" "No savings goals created yet. Use the form above to add one.");

  List.iter
    (fun goal ->
      let card = node "article" "" in
      card##.className := Js.string "goal";
      let p = S.progress goal in
      append card (node "h3" (S.name goal));
      append card
        (node "p"
           (match S.deadline goal with
           | None -> "Deadline: None"
           | Some date -> "Deadline: " ^ date));
      append card
        (node "p"
           (Printf.sprintf "%s saved of %s · %s remaining"
              (money p.saved) (money (S.target goal)) (money p.remaining)));
      let bar = node "progress" "" in
      bar##setAttribute (Js.string "max") (Js.string "100");
      bar##setAttribute (Js.string "value")
        (Js.string (string_of_float p.percent));
      append card bar;
      append card
        (node "p"
           (Printf.sprintf "%.1f%% complete%s" p.percent
              (if p.complete then " — Goal Reached! 🎉" else "")));

      let label = node "label" "Contribution amount ($)" in
      let amount = Dom_html.createInput document in
      amount##setAttribute (Js.string "type") (Js.string "number");
      amount##setAttribute (Js.string "min") (Js.string "0.01");
      amount##setAttribute (Js.string "step") (Js.string "0.01");
      amount##setAttribute (Js.string "placeholder") (Js.string "25.00");
      append label amount;
      append card label;

      append card
        (button ~cls:"btn btn-primary btn-sm" "Add Contribution" (fun () ->
             match T.parse_amount (Js.to_string amount##.value) with
             | Error error -> message error
             | Ok amount ->
                 apply (S.contribute (S.id goal) ~amount !goals);
                 save_current_profile (S.string_of_goals !goals)));

      append card
        (node "p"
           ("Contributions: "
           ^
           match S.contributions goal with
           | [] -> "None yet"
           | amounts -> String.concat ", " (List.map money amounts)));

      let actions = node "div" "" in
      actions##.className := Js.string "goal-actions";

      append actions
        (button ~cls:"btn btn-outline btn-sm" "Edit" (fun () ->
             editing := Some (S.id goal);
             set_value "goal-name" (S.name goal);
             set_value "goal-target" (Printf.sprintf "%.2f" (S.target goal));
             set_value "goal-deadline"
               (Option.value ~default:"" (S.deadline goal));
             text (element "save-goal") "Save Changes";
             (element "cancel-edit")##removeAttribute (Js.string "hidden");
             (input "goal-name")##focus;
             message "Editing this goal."));

      append actions
        (button ~cls:"btn btn-outline btn-sm" "Delete" (fun () ->
             if
               Js.to_bool
                 (Dom_html.window##confirm
                    (Js.string
                       ("Delete " ^ S.name goal
                      ^ " and its contribution history?")))
             then (
               if !editing = Some (S.id goal) then reset_form ();
               apply (S.delete_goal (S.id goal) !goals);
               save_current_profile (S.string_of_goals !goals))));

      append card actions;
      append container card)
    !goals

(** [save ()] creates a savings goal or updates the goal currently being
    edited, then saves the updated goals for the current profile. *)
let save () =
  match T.parse_amount (value "goal-target") with
  | Error error -> message error
  | Ok target -> (
      let name = value "goal-name" in
      let deadline =
        match String.trim (value "goal-deadline") with
        | "" -> None
        | date -> Some date
      in
      let result =
        match !editing with
        | Some id -> S.edit_goal id ~name ~target ~deadline !goals
        | None ->
            Result.bind (S.next_goal_id !goals) (fun id ->
                Result.bind (S.create_goal ~id ~name ~target ~deadline)
                  (fun goal -> S.add_goal goal !goals))
      in
      match result with
      | Error error -> message error
      | Ok _ ->
          reset_form ();
          apply result;
          save_current_profile (S.string_of_goals !goals))

(** [add_quick_tx ()] creates a transaction from the transaction form or
    updates the transaction currently being edited. *)
let add_quick_tx () =
  match
    ( T.parse_amount (value "tx-amount"),
      T.parse_date (value "tx-date"),
      T.parse_transaction_type (select_value "tx-type"),
      T.parse_text "Category" (value "tx-category"),
      T.parse_text "Description" (value "tx-desc") )
  with
  | Ok amount, Ok date, Ok tx_type, Ok category, Ok description -> (
      let was_editing = !editing_tx <> None in

      let id =
        match !editing_tx with
        | Some existing_id -> existing_id
        | None -> T.next_transaction_id !transactions
      in

      let tx =
        T.create_transaction id amount date description category tx_type
      in

      let result =
        match !editing_tx with
        | Some existing_id ->
            T.edit_transaction existing_id tx !transactions
        | None -> T.add_transaction tx !transactions
      in

      match result with
      | Error err -> message err
      | Ok updated ->
          transactions := updated;
          set_value "tx-amount" "";
          reset_transaction_edit ();
          render ();
          message
            (if was_editing then
               "Transaction updated successfully."
             else
               "Transaction added successfully."))
  | Error err, _, _, _, _
  | _, Error err, _, _, _
  | _, _, Error err, _, _
  | _, _, _, Error err, _
  | _, _, _, _, Error err ->
      message err

let add_quick_budget () =
  match T.parse_amount (value "budget-limit") with
  | Error err -> message err
  | Ok limit_val -> (
      let m = value "budget-month" in
      let cat = value "budget-category" in
      match B.create_budget ~month:m ~category:cat ~limit:limit_val with
      | Error err -> message err
      | Ok new_b -> (
          let res =
            match B.get_budget ~month:m ~category:cat !budgets with
            | Some _ -> B.edit_budget ~month:m ~category:cat new_b !budgets
            | None -> B.add_budget new_b !budgets
          in
          match res with
          | Error err -> message err
          | Ok updated ->
              budgets := updated;
              set_value "budget-limit" "";
              render_dashboard ();
              message "Budget updated successfully."))

let profile_exists name =
  List.exists
    (fun existing ->
      profile_storage_id existing = profile_storage_id name)
    !profiles

let rec open_profile name =
  let id = profile_storage_id name in
  profile_id := Some id;
  goals := [];
  (element "profile-panel")##setAttribute (Js.string "hidden") (Js.string "");
  (element "app")##removeAttribute (Js.string "hidden");
  text (element "current-profile") ("Profile: " ^ name);

  let file_string = load_file storage_file id in
  if file_string = "" then
    message "New profile loaded. Try adding a transaction or goal!"
  else
    String.split_on_char '\n' file_string
    |> List.iter (fun line ->
           match S.load_goal line with
           | Error error -> message error
           | Ok goal -> apply (S.add_goal goal !goals));

  render ()

and render_profiles () =
  let container = element "profile-list" in
  text container "";
  if !profiles = [] then
    append container (node "p" "No profiles saved yet.")
  else
    List.iter
      (fun name ->
        let b =
          button ~cls:"btn btn-outline" name (fun () -> open_profile name)
        in
        append container b)
      !profiles

(** [create_profile name] creates and saves a new profile with the given
    name, then opens it if the name is valid and not already in use. *)
let create_profile name =
  let clean_name = String.trim name in
  if clean_name = "" then
    text (element "profile-message") "Please enter a profile name."
  else if profile_exists clean_name then
    text (element "profile-message") "Profile already exists. Select it above."
  else (
    profiles := !profiles @ [ clean_name ];
    save_profiles !profiles;
    render_profiles ();
    open_profile clean_name)

let () =
  profiles := load_profiles ();
  if load_file storage_file "default" <> "" && not (profile_exists "default") then (
    profiles := "default" :: !profiles;
    save_profiles !profiles);

  render_profiles ();

  let create_form =
    Js.Opt.get
      (Dom_html.CoerceTo.form (element "create-profile-form"))
      (fun () -> failwith "Missing create profile form")
  in

  create_form##.onsubmit :=
    Dom_html.handler (fun _ ->
        let name = value "new-profile-name" in
        create_profile name;
        set_value "new-profile-name" "";
        Js._false);

  let form =
    Js.Opt.get
      (Dom_html.CoerceTo.form (element "goal-form"))
      (fun () -> failwith "Missing goal form")
  in

  form##.onsubmit :=
    Dom_html.handler (fun _ ->
        save ();
        Js._false);

  let tx_form =
    Js.Opt.get
      (Dom_html.CoerceTo.form (element "quick-tx-form"))
      (fun () -> failwith "Missing quick tx form")
  in

  tx_form##.onsubmit :=
    Dom_html.handler (fun _ ->
        add_quick_tx ();
        Js._false);

  let budget_form =
    Js.Opt.get
      (Dom_html.CoerceTo.form (element "quick-budget-form"))
      (fun () -> failwith "Missing quick budget form")
  in

  budget_form##.onsubmit :=
    Dom_html.handler (fun _ ->
        add_quick_budget ();
        Js._false);

  click (element "refresh-analytics") render_dashboard;

  (select "analytics-period")##.onchange :=
    Dom_html.handler (fun _ ->
        render_dashboard ();
        Js._false);

  (* Refresh the transaction list whenever a filter changes. *)
  (input "transaction-search")##.onchange :=
    Dom_html.handler (fun _ ->
        render_transactions ();
        Js._false);

  (input "transaction-category-filter")##.onchange :=
    Dom_html.handler (fun _ ->
        render_transactions ();
        Js._false);

  (input "transaction-date-filter")##.onchange :=
    Dom_html.handler (fun _ ->
        render_transactions ();
        Js._false);

  (select "transaction-type-filter")##.onchange :=
    Dom_html.handler (fun _ ->
        render_transactions ();
        Js._false);

  click (element "tx-cancel-edit") (fun () ->
      reset_transaction_edit ();
      set_value "tx-amount" "";
      set_value "tx-date" "2026-11-20";
      set_value "tx-category" "Food";
      set_value "tx-desc" "Groceries";
      (select "tx-type")##.value := Js.string "expense";
      message "Transaction edit cancelled.");

  click (element "cancel-edit") (fun () ->
      reset_form ();
      message "Edit cancelled.");

  click (element "logout") (fun () ->
      goals := [];
      profile_id := None;
      editing_tx := None;
      reset_form ();
      reset_transaction_edit ();
      (element "app")##setAttribute (Js.string "hidden") (Js.string "");
      (element "profile-panel")##removeAttribute (Js.string "hidden");
      render_profiles ();
      text (element "profile-message") "Choose or create a profile.")
