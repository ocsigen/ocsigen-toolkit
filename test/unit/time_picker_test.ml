(* The values chosen on the dial of the time picker *)

open Ot.Time_picker

let failures = ref 0

let check name expected result =
  if expected <> result
  then (
    incr failures;
    Printf.eprintf "%s: %s, not %s\n" name result expected
  )

let string_of_time (h, m) = Printf.sprintf "%d:%02d" h m

let point radius degrees =
  let angle = degrees *. Float.pi /. 180. in
  radius *. sin angle, -.radius *. cos angle

let at ?(h24 = true) ?(minute_step = 1) ?(from = 10, 30) step radius degrees =
  time_at ~h24 ~minute_step step from (point radius degrees)
  |> Option.fold ~none:"nothing" ~some:string_of_time

(* Each value has a sector of the same size, centered on it: the first and the
   last angles of the sector give the value, on the whole circle *)
let check_sectors name ~count at value =
  let size = 360. /. float_of_int count in
  for i = 0 to count - 1 do
    List.iter
      (fun offset ->
        let degrees = (float_of_int i +. offset) *. size in
        let degrees = if degrees < 0. then degrees +. 360. else degrees in
        check
          (Printf.sprintf "%s at %.2f degrees" name degrees)
          (string_of_time (value i))
          (at degrees)
      )
      [-0.49; 0.; 0.49]
  done

let () =
  check_sectors "multiples of 5" ~count:12 (at ~minute_step:5 Minutes 40.)
    (fun i -> 10, 5 * i
  );
  check_sectors "minutes" ~count:60 (at Minutes 40.) (fun i -> 10, i);
  check_sectors "24h, outer ring" ~count:12 (at Hours 40.) (fun i -> i + 12, 30);
  check_sectors "24h, inner ring" ~count:12 (at Hours 25.) (fun i -> i, 30);
  check_sectors "12h, morning" ~count:12 (at ~h24:false Hours 40.) (fun i ->
      i, 30
  );
  check_sectors "12h, afternoon" ~count:12
    (at ~h24:false ~from:(15, 30) Hours 40.)
    (fun i -> i + 12, 30);
  check "center of the dial" "nothing" (at Minutes 2. 90.)

(* The hand points to the value *)
let () =
  let check step (h, m) =
    let time = h, m in
    check "hand" (string_of_time time)
      (time_at ~h24:true ~minute_step:1 step time
         (position_of ~h24:true step time)
      |> Option.fold ~none:"nothing" ~some:string_of_time
      )
  in
  for h = 0 to 23 do
    check Hours (h, 0)
  done;
  for m = 0 to 59 do
    check Minutes (0, m)
  done

let () =
  let round ~round_5 t = string_of_time (round_time ~round_5 t) in
  check "round 10:17" "10:15" (round ~round_5:true (10, 17));
  check "round 10:18" "10:20" (round ~round_5:true (10, 18));
  check "round 10:57" "10:55" (round ~round_5:true (10, 57));
  check "round 10:58" "11:00" (round ~round_5:true (10, 58));
  check "round 23:58" "23:55" (round ~round_5:true (23, 58));
  check "10:17 without round_5" "10:17" (round ~round_5:false (10, 17))

let () =
  let move ?(round_5 = false) step delta t =
    string_of_time (move_time ~round_5 step delta t)
  in
  check "hour after 23" "0:17" (move Hours 1 (23, 17));
  check "hour before 0" "23:17" (move Hours (-1) (0, 17));
  check "minute after 59" "10:00" (move Minutes 1 (10, 59));
  check "minute before 0" "10:59" (move Minutes (-1) (10, 0));
  check "5 minutes after 55" "10:00" (move ~round_5:true Minutes 1 (10, 55));
  check "5 minutes before 0" "10:55" (move ~round_5:true Minutes (-1) (10, 0))

let () = exit (min 1 !failures)
