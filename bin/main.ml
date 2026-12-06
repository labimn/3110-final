open Js_of_ocaml
module S = Spendwise.Savings

let document = Dom_html.document
let goals = ref []
let editing = ref None
let profile_id = ref None
let profiles_key = "spendwise-profiles"
let profiles = ref []

let storage_file = "spendwise-goals.swg"

(** We currently store the data in the browser's localStorage. This is persistent upon reloading and closing the browser. *)
let storage =
  Js.Optdef.get Dom_html.window##.localStorage (fun () ->
      failwith "Browser localStorage is unavailable")

(** Builds the localStorage key for a profile, retaining the existing default key. *)
let storage_key key profile_id =
  if profile_id = "default" then key else key ^ ":" ^ profile_id

(** Normalize the profile name internally *)
let profile_storage_id name = String.lowercase_ascii (String.trim name)

(** Retrieves the saved goals document for a profile. *)
let load_file key profile_id =
  let saved = storage##getItem (Js.string (storage_key key profile_id)) in
  if Js.Opt.test saved then
    Js.to_string (Js.Opt.get saved (fun () -> Js.string ""))
  else ""

(** Save the complete goals document for a profile after every goal change with content. *)
let save_file key profile_id content =
  storage##setItem (Js.string (storage_key key profile_id)) (Js.string content)

(** Retrieves the currently active profile ID. *)
let get_current_profile () =
  match !profile_id with
  | Some id -> id
  | None -> failwith "No profile is open"

(** Saves the current profile's data. *)
let save_current_profile content =
  save_file storage_file (get_current_profile ()) content

(** Reads the data in profiles_key, formats it into a list of profile names. *)
let load_profiles () =
  let saved = storage##getItem (Js.string profiles_key) in
  if Js.Opt.test saved then
    Js.to_string (Js.Opt.get saved (fun () -> Js.string ""))
    |> String.split_on_char '\n'
    |> List.map String.trim
    |> List.filter (fun name -> name <> "")
  else []

(** Saves the list of profile names to profiles_key *)
let save_profiles names =
  storage##setItem (Js.string profiles_key)
    (Js.string (String.concat "\n" names))

(** Retrieves the DOM element with the given string id. *)
let element id = Dom_html.getElementById id

(** Retrieves the input DOM element with the given string id. Raises Failure if given string id does not exist or cannot be coerced into an inputElement *)
let input id =
  Js.Opt.get
    (Dom_html.CoerceTo.input (element id))
    (fun () -> failwith ("Missing input: " ^ id))

(** Get the value of an input element as a string. *)
let value id = Js.to_string (input id)##.value

(** Sets the value of the input with string id to value*)
let set_value id value = (input id)##.value := Js.string value

(** Set the text of a DOM node to value. *)
let text node value = node##.textContent := Js.some (Js.string value)

(** Append a child node to a parent node. *)
let append parent child = Dom.appendChild parent child

(** Returns a new DOM element with the given tag and text content. *)
let node tag content =
  let result = document##createElement (Js.string tag) in
  text result content;
  result

(** Display value on the page*)
let message value = text (element "message") value

(** Attach a callback function to a button's click event. *)
let click button callback =
  button##.onclick :=
    Dom_html.handler (fun _ ->
        callback ();
        Js._false)

(** Create a button with the given label and click callback function. *)
let button label callback =
  let result = Dom_html.createButton document in
  result##setAttribute (Js.string "type") (Js.string "button");
  text result label;
  click result callback;
  result

(** Format a number as USD. *)
let money amount = Printf.sprintf "$%.2f" amount

(** Clears the goal form and exit editing mode. *)
let reset_form () =
  editing := None;
  List.iter
    (fun id -> set_value id "")
    [ "goal-name"; "goal-target"; "goal-deadline" ];
  text (element "save-goal") "Create goal";
  (element "cancel-edit")##setAttribute (Js.string "hidden") (Js.string "")

(** Applies a goal update. *)
let rec apply result =
  match result with
  | Error error -> message error
  | Ok updated ->
      goals := updated;
      message "Saved for this session.";
      render ()

(** Renders the current savings goals and their controls. *)
and render () =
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
             match
               Spendwise.Transaction.parse_amount (Js.to_string amount##.value)
             with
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

(** Checks if the goal form is valid and creates or updates a savings goal. *)
let save () =
  match Spendwise.Transaction.parse_amount (value "goal-target") with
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

(** Check if the given name is the name of an existing profile. *)
let profile_exists name =
  List.exists
    (fun existing ->
      profile_storage_id existing = profile_storage_id name)
    !profiles

(** Opens the profile with the given name. Removes the profile panel and renders the data of the profile.*)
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

(** Goes through the list of profiles and appends them to the profile list container.*)
and render_profiles () =
  let container = element "profile-list" in
  text container "";
  if !profiles = [] then
    append container (node "p" "No profiles yet. Create one below.");
  List.iter
    (fun name -> append container (button name (fun () -> open_profile name)))
    !profiles

(** Adds a new profile with the name provided and saves it to storage. *)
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
  profiles := load_profiles ();
  if load_file storage_file "default" <> "" && not (profile_exists "default") then (
    profiles := "default" :: !profiles;
    save_profiles !profiles);
  render_profiles ();
  form##.onsubmit :=
    Dom_html.handler (fun _ ->
        save ();
        Js._false);
  let create_form =
    Js.Opt.get
      (Dom_html.CoerceTo.form (element "create-profile-form"))
      (fun () -> failwith "Missing create profile form")
  in
  create_form##.onsubmit :=
    Dom_html.handler (fun _ ->
        create_profile (value "new-profile-name");
        (input "new-profile-name")##.value := Js.string "";
        Js._false);
  click (element "cancel-edit") (fun () ->
      reset_form ();
      message "Edit cancelled.");
  (* On logout clear the stored profile data and render the profile list *)
  click (element "logout") (fun () ->
      goals := [];
      profile_id := None;
      reset_form ();
      (element "app")##setAttribute (Js.string "hidden") (Js.string "");
      (element "profile-panel")##removeAttribute (Js.string "hidden");
      render_profiles ();
      text (element "profile-message") "Choose or create a profile.")
