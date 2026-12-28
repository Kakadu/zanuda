  $ dune build @check
$ dune show pp false_positives.ml
  $ ../zanuda.exe -no-check-filesystem -no-match_bool -no-eta_reduction -no-top_file_license -dir . -ordjsonl /dev/null | sed '/^[[:space:]]*$/d'
  File "lib.ml", line 1, characters 8-12:
  1 | let rec _foo x = _foo x
              ^^^^
  Alert zanuda-linter: Identifier `_foo` used somewhere else but supposed to be unused.
  File "lib.ml", line 2, characters 4-8:
  2 | let _boo x = 1+x
          ^^^^
  Alert zanuda-linter: Identifier `_boo` used somewhere else but supposed to be unused.
  File "lib.ml", line 6, characters 6-11:
  6 |   let _true = "true"  in
            ^^^^^
  Alert zanuda-linter: Identifier `_true` used somewhere else but supposed to be unused.
  File "lib.ml", line 10, characters 6-11:
  10 |   let _true = "true"  in
             ^^^^^
  Alert zanuda-linter: Identifier `_true` used somewhere else but supposed to be unused.
  File "lib.ml", line 20, characters 12-14:
  20 | let _fcases _x = function true -> 1 | false ->  2+_x
                   ^^
  Alert zanuda-linter: Identifier `_x` used somewhere else but supposed to be unused.
  File "lib.ml", line 21, characters 11-13:
  21 | let _fbody _x = 2+_x
                  ^^
  Alert zanuda-linter: Identifier `_x` used somewhere else but supposed to be unused.
  File "lib.ml", line 35, characters 15-20:
  35 | let ((_, _) as _pair) = (1, 2)
                      ^^^^^
  Alert zanuda-linter: Identifier `_pair` used somewhere else but supposed to be unused.
  File "lib.ml", line 39, characters 17-23:
  39 |   let ((_, _) as _local) = x in
                        ^^^^^^
  Alert zanuda-linter: Identifier `_local` used somewhere else but supposed to be unused.
  File "lib.ml", line 42, characters 24-28:
  42 | let argument ((_, _) as _arg) = fst _arg
                               ^^^^
  Alert zanuda-linter: Identifier `_arg` used somewhere else but supposed to be unused.
  File "lib.ml", line 45, characters 15-21:
  45 |   | Some (_ as _value) when _value > 0 -> true
                      ^^^^^^
  Alert zanuda-linter: Identifier `_value` used somewhere else but supposed to be unused.
  File "lib.ml", line 49, characters 33-39:
  49 | let shadowed (_ as _outer) = fun _outer -> _outer + 1
                                        ^^^^^^
  Alert zanuda-linter: Identifier `_outer` used somewhere else but supposed to be unused.
