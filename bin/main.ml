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
let profile_id = ref None
let profiles_key = "spendwise-profiles"
let profiles = ref []

let storage_file = "spendwise-goals.swg"

(* Store profile data in browser localStorage. *)
let storage =
  Js.Optdef.get Dom_html.window##.localStorage (fun () ->
      failwith "Browser localStorage is unavailable")

(* Build localStorage key per profile. *)
let storage_key key profile_id =
  if profile_id = "default" then key else key ^ ":" ^ profile_id

(* Normalize profile names for keys. *)
let profile_storage_id name = String.lowercase_ascii (String.trim name)

(* Load saved goals text for a profile. *)
let load_file key profile_id =
  let saved = storage##getItem (Js.string (storage_key key profile_id)) in
  if Js.Opt.test saved then
    Js.to_string (Js.Opt.get saved (fun () -> Js.string ""))
  else ""

(* Save goals text for a profile. *)
let save_file key profile_id content =
  storage##setItem (Js.string (storage_key key profile_id)) (Js.string content)

(* Get active profile ID or fail if none is open. *)
let get_current_profile () =
  match !profile_id with
  | Some id -> id
  | None -> failwith "No profile is open"

(* Save current profile goals to localStorage. *)
let save_current_profile content =
  save_file storage_file (get_current_profile ()) content

(* Load saved profile names. *)
let load_profiles () =
  let saved = storage##getItem (Js.string profiles_key) in
  if Js.Opt.test saved then
    Js.to_string (Js.Opt.get saved (fun () -> Js.string ""))
    |> String.split_on_char '\n'
    |> List.map String.trim
    |> List.filter (fun name -> name <> "")
  else []

(* Save profile names list. *)
let save_profiles names =
  storage##setItem (Js.string profiles_key)
    (Js.string (String.concat "\n" names))

(* Look up DOM element by ID. *)
let element id = Dom_html.getElementById id

(* Look up form input element by ID. *)
let input id =
  Js.Opt.get
    (Dom_html.CoerceTo.input (element id))
    (fun () -> failwith ("Missing input: " ^ id))

(* Look up select element by ID. *)
let select id =
  Js.Opt.get
    (Dom_html.CoerceTo.select (element id))
    (fun () -> failwith ("Missing select: " ^ id))

(* Read trimmed/raw input value. *)
let value id = Js.to_string (input id)##.value

(* Set input value. *)
let set_value id value = (input id)##.value := Js.string value

(* Set text content of a DOM node. *)
let text node value = node##.textContent := Js.some (Js.string value)

(* Append child to parent node. *)
let append parent child = Dom.appendChild parent child

(* Create element with text content. *)
let node tag content =
  let result = document##createElement (Js.string tag) in
  text result content;
  result

(* Display status message on page. *)
let message value = text (element "message") value

(* Attach click handler to a DOM element. *)
let click button callback =
  button##.onclick :=
    Dom_html.handler (fun _ ->
        callback ();
        Js._false)

(* Create a button with label and click callback. *)
let button label callback =
  let result = Dom_html.createButton document in
  result##setAttribute (Js.string "type") (Js.string "button");
  text result label;
  click result callback;
  result

(* Format float as USD currency. *)
let money amount = Printf.sprintf "$%.2f" amount

(* Read selected period from dropdown. *)
let current_period () =
  match Js.to_string (select "analytics-period")##.value with
  | "weekly" -> A.Weekly
  | "yearly" -> A.Yearly
  | _ -> A.Monthly

(* Convert warning variant to readable label. *)
let warning_label = function
  | B.Below_threshold -> "On track"
  | B.Approaching_limit -> "Approaching limit (80%+)"
  | B.At_limit -> "At limit"
  | B.Over_limit -> "Over limit"

(* Render dashboard summary, category chart bars, trend, and budgets. *)
let render_dashboard () =
  let period = current_period () in
  let anchor = value "analytics-anchor" in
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
      append ov_box
        (node "p"
           (Printf.sprintf "Income: %s · Expenses: %s · Balance: %s"
              (money o.total_income) (money o.total_expenses)
              (money o.remaining_balance)));
      append bd_box (node "h3" "Spending by category");
      if summary.expenses_by_category = [] then
        append bd_box (node "p" "No expenses in this period yet.")
      else
        List.iter
          (fun (item : A.category_breakdown) ->
            let row = node "div" "" in
            let bar = node "progress" "" in
            bar##setAttribute (Js.string "max") (Js.string "100");
            bar##setAttribute (Js.string "value")
              (Js.string (string_of_float item.percentage));
            append row
              (node "p"
                 (Printf.sprintf "%s: %s (%.1f%%)" item.category
                    (money item.amount) item.percentage));
            append row bar;
            append bd_box row)
          summary.expenses_by_category;
      append tr_box (node "h3" "Monthly spending trend");
      let trend = A.monthly_spending_trend !transactions in
      if trend = [] then
        append tr_box (node "p" "No monthly expense history yet.")
      else
        List.iter
          (fun (ym, amt) ->
            append tr_box (node "p" (ym ^ ": " ^ money amt)))
          trend;
      let month_str =
        if String.length anchor >= 7 then String.sub anchor 0 7 else "2026-11"
      in
      append bg_box (node "h3" ("Budgets (" ^ month_str ^ ")"));
      let b_items = A.budget_overview ~month:month_str !budgets !transactions in
      if b_items = [] then
        append bg_box (node "p" "No budgets set for this month.")
      else
        List.iter
          (fun (cat, (bs : B.summary)) ->
            append bg_box
              (node "p"
                 (Printf.sprintf "%s: spent %s, remaining %s [%s]" cat
                    (money bs.spent) (money bs.remaining)
                    (warning_label bs.warning))))
          b_items

(* Reset goal form inputs and edit state. *)
let reset_form () =
  editing := None;
  List.iter
    (fun id -> set_value id "")
    [ "goal-name"; "goal-target"; "goal-deadline" ];
  text (element "save-goal") "Create goal";
  (element "cancel-edit")##setAttribute (Js.string "hidden") (Js.string "")

(* Apply goal result and refresh UI. *)
let rec apply result =
  match result with
  | Error error -> message error
  | Ok updated ->
      goals := updated;
      message "Saved for this session.";
      render ()

(* Render savings goals and dashboard sections. *)
and render () =
  render_dashboard ();
  let container = element "goals" in
  text container "";
  if !goals = [] then
    append container
      (node "p" "No savings goals yet. Create your first goal above.");
  List.iter
    (fun goal ->
      let card = node "article" "" in
      card##.className := Js.string "goal";
      let p = S.progress goal in
      append card (node "h3" (S.name goal));
      append card
        (node "p"
           (match S.deadline goal with
           | None -> "No deadline"
           | Some date -> "Deadline: " ^ date));
      append card
        (node "p"
           (Printf.sprintf "%s saved of %s · %s remaining" (money p.saved)
              (money (S.target goal))
              (money p.remaining)));
      let bar = node "progress" "" in
      bar##setAttribute (Js.string "max") (Js.string "100");
      bar##setAttribute (Js.string "value")
        (Js.string (string_of_float p.percent));
      bar##setAttribute (Js.string "aria-label")
        (Js.string (S.name goal ^ " savings progress"));
      append card bar;
      append card
        (node "p"
           (Printf.sprintf "%.1f%% complete%s" p.percent
              (if p.complete then " — Goal reached!" else "")));
      let label = node "label" "Contribution amount ($) " in
      let amount = Dom_html.createInput document in
      amount##setAttribute (Js.string "type") (Js.string "number");
      amount##setAttribute (Js.string "min") (Js.string "0.01");
      amount##setAttribute (Js.string "step") (Js.string "0.01");
      append label amount;
      append card label;
      append card
        (button "Add contribution" (fun () ->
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
      append card
        (button "Edit" (fun () ->
             editing := Some (S.id goal);
             set_value "goal-name" (S.name goal);
             set_value "goal-target" (Printf.sprintf "%.2f" (S.target goal));
             set_value "goal-deadline"
               (Option.value ~default:"" (S.deadline goal));
             text (element "save-goal") "Save changes";
             (element "cancel-edit")##removeAttribute (Js.string "hidden");
             (input "goal-name")##focus;
             message "Editing this goal. Contributions will be preserved."));
      append card
        (button "Delete" (fun () ->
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
      append container card)
    !goals

(* Create or update a savings goal from form inputs. *)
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

(* Add a transaction from dashboard form and refresh analytics. *)
let add_quick_tx () =
  match
    ( T.parse_amount (value "tx-amount"),
      T.parse_date (value "tx-date"),
      T.parse_transaction_type (Js.to_string (select "tx-type")##.value),
      T.parse_text "Category" (value "tx-category"),
      T.parse_text "Description" (value "tx-desc") )
  with
  | Ok amount, Ok date, Ok tx_type, Ok category, Ok description -> (
      let id = T.next_transaction_id !transactions in
      let tx = T.create_transaction id amount date description category tx_type in
      match T.add_transaction tx !transactions with
      | Error err -> message err
      | Ok updated ->
          transactions := updated;
          set_value "tx-amount" "";
          render_dashboard ();
          message "Transaction added and dashboard updated.")
  | Error err, _, _, _, _
  | _, Error err, _, _, _
  | _, _, Error err, _, _
  | _, _, _, Error err, _
  | _, _, _, _, Error err ->
      message err

(* Create or replace a monthly budget from dashboard form and refresh. *)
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
              message "Budget updated."))

(* Check whether profile already exists. *)
let profile_exists name =
  List.exists
    (fun existing ->
      profile_storage_id existing = profile_storage_id name)
    !profiles

(* Open a profile and render goals + dashboard. *)
let rec open_profile name =
  let id = profile_storage_id name in
  profile_id := Some id;
  goals := [];
  (element "profile-panel")##setAttribute (Js.string "hidden") (Js.string "");
  (element "app")##removeAttribute (Js.string "hidden");
  text (element "current-profile") ("Profile: " ^ name);
  let file_string = load_file storage_file id in
  if file_string = "" then
    message "No saved goals for this profile yet."
  else
    String.split_on_char '\n' file_string
    |> List.iter (fun line ->
           match S.load_goal line with
           | Error error -> message error
           | Ok goal -> apply (S.add_goal goal !goals));
  render ()

(* Render profile buttons. *)
and render_profiles () =
  let container = element "profile-list" in
  text container "";
  if !profiles = [] then
    append container (node "p" "No profiles yet. Create one below.");
  List.iter
    (fun name -> append container (button name (fun () -> open_profile name)))
    !profiles

(* Create a new profile and open it. *)
let create_profile name =
  let name = String.trim name in
  if name = "" then
    text (element "profile-message") "Enter a profile name."
  else if profile_exists name then
    text (element "profile-message")
      "That profile already exists. Select it above."
  else (
    profiles := !profiles @ [ name ];
    save_profiles !profiles;
    render_profiles ();
    open_profile name)

let () =
  let form =
    Js.Opt.get
      (Dom_html.CoerceTo.form (element "goal-form"))
      (fun () -> failwith "Missing goal form")
  in
  let tx_form =
    Js.Opt.get
      (Dom_html.CoerceTo.form (element "quick-tx-form"))
      (fun () -> failwith "Missing quick tx form")
  in
  let budget_form =
    Js.Opt.get
      (Dom_html.CoerceTo.form (element "quick-budget-form"))
      (fun () -> failwith "Missing quick budget form")
  in
  profiles := load_profiles ();
  if load_file storage_file "default" <> "" && not (profile_exists "default") then (
    profiles := "default" :: !profiles;
    save_profiles !profiles);
  render_profiles ();
  form##.onsubmit :=
    Dom_html.handler (fun _ ->
        save ();
        Js._false);
  tx_form##.onsubmit :=
    Dom_html.handler (fun _ ->
        add_quick_tx ();
        Js._false);
  budget_form##.onsubmit :=
    Dom_html.handler (fun _ ->
        add_quick_budget ();
        Js._false);
  click (element "refresh-analytics") render_dashboard;
  (select "analytics-period")##.onchange :=
    Dom_html.handler (fun _ ->
        render_dashboard ();
        Js._false);
  click (element "cancel-edit") (fun () ->
      reset_form ();
      message "Edit cancelled.");
  click (element "logout") (fun () ->
      goals := [];
      profile_id := None;
      reset_form ();
      (element "app")##setAttribute (Js.string "hidden") (Js.string "");
      (element "profile-panel")##removeAttribute (Js.string "hidden");
      render_profiles ();
      text (element "profile-message") "Choose or create a profile.")
