open Survey_stats

let close ?(eps = 1e-8) a b = assert (Float.abs (a -. b) < eps)
let fails f = match f () with
  | exception Invalid_argument _ -> ()
  | _ -> assert false

let some = function Some x -> x | None -> assert false

let () =
  close (Sample.z_of_confidence 0.95) 1.959963984540054;
  close (Sample.z_of_confidence 0.99) 2.5758293035489004;
  close (Sample.z_of_confidence 0.5) 0.6744897501960817;
  assert (Sample.for_proportion ~margin:0.05 () = 385);
  assert (Sample.for_proportion ~population:1000 ~margin:0.05 () = 278);
  assert (Sample.for_proportion ~confidence:0.99 ~margin:0.03 () = 1844);
  assert (Sample.for_proportion ~population:10 ~margin:0.01 () = 10);
  assert (Sample.for_mean ~sd:15. ~margin:3. () = 97);
  close (Sample.margin_of_error 385) 0.04994450700;
  close (Sample.margin_of_error ~population:385 385) 0.;
  assert (Sample.invitations ~response_rate:0.25 100 = 400);
  assert (Sample.invitations ~response_rate:0.3 385 = 1284);
  fails (fun () -> Sample.for_proportion ~margin:0. ());
  fails (fun () -> Sample.z_of_confidence 1.);
  fails (fun () -> Sample.margin_of_error ~population:10 11);
  (* reference values calculated with NumPy *)
  let scores =
    [| [| 4.; 5.; 4.; 2. |]; [| 3.; 3.; 4.; 3. |]; [| 5.; 5.; 5.; 4. |];
       [| 2.; 1.; 2.; 3. |]; [| 4.; 4.; 3.; 5. |]; [| 1.; 2.; 2.; 1. |] |] in
  close (Reliability.alpha scores) 0.8828584350972412;
  let last = (Reliability.items scores).(3) in
  close (some last.item_total_r) 0.48066751228618215;
  close (some last.alpha_if_deleted) 0.9430255402750489;
  close last.mean 3.;
  close (Reliability.reverse ~low:1. ~high:5. 2.) 4.;
  fails (fun () -> Reliability.alpha [| [| 1.; 2. |]; [| 1. |] |]);
  fails (fun () -> Reliability.alpha [| [| 3.; 3. |]; [| 3.; 3. |] |]);
  print_endline "all tests passed"
