(** Planning and checking questionnaire surveys.

    Functions raise [Invalid_argument] when an input makes the result
    meaningless, for example a proportion outside 0 to 1. *)

(** Sample size and precision for simple random samples. *)
module Sample : sig
  val z_of_confidence : float -> float
  (** Two-sided standard normal critical value.
      [z_of_confidence 0.95] is about 1.96. Requires a level strictly
      between 0 and 1. *)

  val for_proportion :
    ?confidence:float -> ?proportion:float -> ?population:int ->
    margin:float -> unit -> int
  (** Respondents needed to estimate a proportion to within [margin]
      (0.05 means 5 percentage points), rounded up. [confidence] defaults to
      0.95 and [proportion] to 0.5, the most cautious choice. Giving
      [population] applies the finite population correction. *)

  val for_mean :
    ?confidence:float -> ?population:int ->
    sd:float -> margin:float -> unit -> int
  (** Respondents needed to estimate a mean to within [margin], given an
      expected standard deviation [sd] in the same units. *)

  val margin_of_error :
    ?confidence:float -> ?proportion:float -> ?population:int -> int -> float
  (** Margin of error for a proportion from a sample of the given size. *)

  val invitations : response_rate:float -> int -> int
  (** [invitations ~response_rate n] is the number of people to invite to
      expect [n] replies. *)
end

(** Internal-consistency reliability of a scale. Scores are given as one array
    per respondent with one value per item. Reverse-score negatively worded
    items first and remove incomplete rows. *)
module Reliability : sig
  type item = {
    mean : float;
    sd : float;  (** sample standard deviation *)
    item_total_r : float option;
        (** correlation with the sum of the other items; [None] if either
            does not vary *)
    alpha_if_deleted : float option;
        (** [None] for two-item scales or if the remaining totals do not vary *)
  }

  val alpha : float array array -> float
  (** Cronbach's alpha. Needs at least two respondents and two items. *)

  val items : float array array -> item array
  (** Item statistics, in column order. *)

  val reverse : low:float -> high:float -> float -> float
  (** Reverses a score on a scale running from [low] to [high]. *)
end
