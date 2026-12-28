let rec _foo x = _foo x
let _boo x = 1+x
let _ = _boo 5

let cbool =
  let _true = "true"  in
  _true
;;
let cbool2 =
  let _true = "true"  in
  let _true = _true  in
  1
;;
let __ _menhir_action_05 = _menhir_action_05
let __ _menhir_cell1_RULECOMPONENT = _menhir_cell1_RULECOMPONENT
let f1 () =
  let _menhir_action_05 = 1 in
  _menhir_action_05

let _fcases _x = function true -> 1 | false ->  2+_x
let _fbody _x = 2+_x

(** Should not give a warning *)

let __ () = ()


let _menhir_action_1 () = ()
include struct
  let _menhir_run_0  = function
      | None -> _menhir_action_1 ()
      | _ -> ()
end

let ((_, _) as _pair) = (1, 2)
let first = fst _pair + snd _pair

let local x =
  let ((_, _) as _local) = x in
  snd _local

let argument ((_, _) as _arg) = fst _arg

let cases = function
  | Some (_ as _value) when _value > 0 -> true
  | _ -> false

let unused ((x, _) as _unused) = x
let shadowed (_ as _outer) = fun _outer -> _outer + 1
