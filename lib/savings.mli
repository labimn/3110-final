(** Represents a savings goal. *)
type goal

(** Represents the calculated progress of a savings goal. *)
type progress = {
  saved : float;
  remaining : float;
  percent : float;
  complete : bool;
}

(** [create_goal ~id ~name ~target ~deadline] creates a new savings goal
    using the provided field values.
    Returns an error if the ID is not positive, the name is empty, the
    target is invalid, or the deadline is not a valid date. *)
val create_goal :
  id:int ->
  name:string ->
  target:float ->
  deadline:string option ->
  (goal, string) result

(** [id goal] returns the identifier of [goal]. *)
val id : goal -> int

(** [name goal] returns the name of [goal]. *)
val name : goal -> string

(** [target goal] returns the target amount of [goal]. *)
val target : goal -> float

(** [deadline goal] returns the deadline of [goal], if one exists. *)
val deadline : goal -> string option

(** [contributions goal] returns the list of contributions made to [goal]. *)
val contributions : goal -> float list

(** [progress goal] returns the calculated savings progress of [goal],
    including the saved amount, remaining amount, completion percentage,
    and whether the goal is complete. *)
val progress : goal -> progress

(** [add_goal goal goals] adds [goal] to [goals].
    Returns an error if another goal with the same identifier already
    exists. New goals start with no contributions. *)
val add_goal : goal -> goal list -> (goal list, string) result

(** [get_goal id goals] returns the goal with identifier [id],
    or [None] if no matching goal exists. *)
val get_goal : int -> goal list -> goal option

(** [next_goal_id goals] returns the next available goal identifier
    based on the existing goals.
    Returns an error if a valid identifier cannot be generated. *)
val next_goal_id : goal list -> (int, string) result

(** [edit_goal id ~name ~target ~deadline goals] updates the goal
    with identifier [id] using the provided values.
    Preserves the goal's identifier and contribution history.
    Returns an error if no matching goal exists or the updated values
    are invalid. *)
val edit_goal :
  int ->
  name:string ->
  target:float ->
  deadline:string option ->
  goal list ->
  (goal list, string) result

(** [delete_goal id goals] removes the goal with identifier [id]
    from [goals].
    Returns an error if no matching goal exists. *)
val delete_goal : int -> goal list -> (goal list, string) result

(** [contribute id ~amount goals] adds a contribution of [amount]
    to the goal with identifier [id].
    Returns an error if the amount is invalid, the contribution exceeds
    the allowed total, or no matching goal exists. *)
val contribute :
  int -> amount:float -> goal list -> (goal list, string) result

(** [add_contribution goal amount] adds [amount] to [goal]'s
    contribution history and returns the updated goal. *)
val add_contribution : goal -> float -> goal

(** [string_of_goals goals] converts the list of savings goals
    into a string representation. *)
val string_of_goals : goal list -> string

(** [load_goal s] converts the string representation [s] into
    a savings goal.
    Returns an error if the string cannot be parsed into a valid goal. *)
val load_goal : string -> (goal, string) result