let is_finite x = Float.is_finite x

module Sample = struct
  (* Acklam's rational approximation, relative error below 1.2e-9. *)
  let inverse_normal p =
    let poly cs x = List.fold_left (fun acc c -> (acc *. x) +. c) 0. cs in
    let c =
      [ -7.784894002430293e-03; -3.223964580411365e-01; -2.400758277161838;
        -2.549732539343734; 4.374664141464968; 2.938163982698783 ] in
    let d =
      [ 7.784695709041462e-03; 3.224671290700398e-01; 2.445134137142996;
        3.754408661907416; 1. ] in
    let a =
      [ -3.969683028665376e+01; 2.209460984245205e+02; -2.759285104469687e+02;
        1.383577518672690e+02; -3.066479806614716e+01; 2.506628277459239 ] in
    let b =
      [ -5.447609879822406e+01; 1.615858368580409e+02; -1.556989798598866e+02;
        6.680131188771972e+01; -1.328068155288572e+01; 1. ] in
    let tail q = poly c q /. poly d q in
    if p < 0.02425 then tail (sqrt (-2. *. log p))
    else if p > 0.97575 then -.tail (sqrt (-2. *. log (1. -. p)))
    else
      let q = p -. 0.5 in
      let r = q *. q in
      poly a r *. q /. poly b r

  let z_of_confidence level =
    if not (level > 0. && level < 1.) then
      invalid_arg "Survey_stats: confidence must be between 0 and 1";
    (* take the upper tail from the lower one to keep precision *)
    -.inverse_normal ((1. -. level) /. 2.)

  let check_margin m =
    if not (is_finite m && m > 0.) then
      invalid_arg "Survey_stats: margin must be positive"

  let check_proportion p =
    if not (p > 0. && p < 1.) then
      invalid_arg "Survey_stats: proportion must be between 0 and 1"

  let check_population = function
    | Some n when n < 1 -> invalid_arg "Survey_stats: population must be positive"
    | _ -> ()

  (* ignore floating-point noise just above a whole number *)
  let round_up x = int_of_float (ceil (x -. 1e-9))

  let correct population n0 =
    match population with
    | None -> max 1 (round_up n0)
    | Some size ->
      let size' = float_of_int size in
      min size (max 1 (round_up (n0 /. (1. +. ((n0 -. 1.) /. size')))))

  let for_proportion ?(confidence = 0.95) ?(proportion = 0.5) ?population
      ~margin () =
    check_margin margin;
    check_proportion proportion;
    check_population population;
    let z = z_of_confidence confidence in
    correct population
      (z *. z *. proportion *. (1. -. proportion) /. (margin *. margin))

  let for_mean ?(confidence = 0.95) ?population ~sd ~margin () =
    check_margin margin;
    if not (is_finite sd && sd > 0.) then
      invalid_arg "Survey_stats: sd must be positive";
    check_population population;
    let z = z_of_confidence confidence in
    correct population ((z *. sd /. margin) ** 2.)

  let margin_of_error ?(confidence = 0.95) ?(proportion = 0.5) ?population n =
    if n < 1 then invalid_arg "Survey_stats: sample size must be positive";
    check_proportion proportion;
    check_population population;
    let n' = float_of_int n in
    let fpc =
      match population with
      | None -> 1.
      | Some size when n > size ->
        invalid_arg "Survey_stats: sample is larger than the population"
      | Some 1 -> 0.
      | Some size ->
        let size' = float_of_int size in
        sqrt ((size' -. n') /. (size' -. 1.)) in
    z_of_confidence confidence
    *. sqrt (proportion *. (1. -. proportion) /. n')
    *. fpc

  let invitations ~response_rate n =
    if not (response_rate > 0. && response_rate <= 1.) then
      invalid_arg "Survey_stats: response rate must be above 0 and at most 1";
    if n < 0 then invalid_arg "Survey_stats: replies cannot be negative";
    round_up (float_of_int n /. response_rate)
end

module Reliability = struct
  type item = {
    mean : float;
    sd : float;
    item_total_r : float option;
    alpha_if_deleted : float option;
  }

  let sum = Array.fold_left ( +. ) 0.
  let mean x = sum x /. float_of_int (Array.length x)

  let covariance x y =
    let mx = mean x and my = mean y in
    let s = ref 0. in
    Array.iteri (fun i v -> s := !s +. ((v -. mx) *. (y.(i) -. my))) x;
    !s /. float_of_int (Array.length x - 1)

  let variance x = covariance x x

  let check scores =
    if Array.length scores < 2 then
      invalid_arg "Survey_stats: at least two respondents are needed";
    let k = Array.length scores.(0) in
    if k < 2 then invalid_arg "Survey_stats: at least two items are needed";
    Array.iter
      (fun row ->
        if Array.length row <> k then
          invalid_arg "Survey_stats: every respondent needs every item";
        if not (Array.for_all is_finite row) then
          invalid_arg "Survey_stats: scores must be finite")
      scores

  let column scores j = Array.map (fun row -> row.(j)) scores

  let alpha_opt columns =
    let k = float_of_int (Array.length columns) in
    let totals =
      Array.init (Array.length columns.(0)) (fun i ->
          sum (Array.map (fun c -> c.(i)) columns)) in
    let total_variance = variance totals in
    if total_variance > 0. then
      Some (k /. (k -. 1.)
            *. (1. -. (sum (Array.map variance columns) /. total_variance)))
    else None

  let columns scores =
    check scores;
    Array.init (Array.length scores.(0)) (column scores)

  let alpha scores =
    match alpha_opt (columns scores) with
    | Some a -> a
    | None -> invalid_arg "Survey_stats: total scores do not vary"

  let items scores =
    let cols = columns scores in
    let k = Array.length cols in
    Array.mapi
      (fun j x ->
        let others =
          Array.of_list
            (List.filteri (fun m _ -> m <> j) (Array.to_list cols)) in
        let rest =
          Array.mapi
            (fun i _ -> sum (Array.map (fun c -> c.(i)) others)) x in
        let vx = variance x and vr = variance rest in
        { mean = mean x;
          sd = sqrt vx;
          item_total_r =
            (if vx > 0. && vr > 0. then
               Some (covariance x rest /. sqrt (vx *. vr))
             else None);
          alpha_if_deleted = (if k > 2 then alpha_opt others else None) })
      cols

  let reverse ~low ~high score = low +. high -. score
end
