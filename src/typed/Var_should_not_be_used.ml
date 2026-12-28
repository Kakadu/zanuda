[@@@ocaml.text "/*"]

(** Copyright 2021-2026, Kakadu. *)

(** SPDX-License-Identifier: LGPL-3.0-or-later *)

[@@@ocaml.text "/*"]

open Zanuda_core
open Utils

type input = Tast_iterator.iterator

let lint_id = "var_should_not_be_used"
let lint_source = LINT.FPCourse
let level = LINT.Warn

let documentation =
  {|
### What it does
Report identifier starting with '_' and used later

### Why is this bad?
OCaml compiler has a tendency to report warning 26 about unused variables.
Usually this warning could be supressed by adding '_' in the beginning of identifier to make it look like wildcard variable.
But if that identifier is used later it contradicts the purpose of adding undescore in the beginnning.
  |}
  |> String.trim
;;

let describe_as_json () =
  describe_as_clippy_json lint_id ~group:LINT.Style ~impl:LINT.Untyped ~docs:documentation
;;

let msg ppf ident =
  Format.fprintf
    ppf
    "Identifier `%s` used somewhere else but supposed to be unused."
    (Ident.name ident)
;;

let report = Utils.make_reporter lint_id msg

let length_of_loc loc =
  loc.Location.loc_end.Lexing.pos_cnum - loc.Location.loc_start.Lexing.pos_cnum
;;

let is_name_suspicious txt =
  (* TODO(Kakadu): Invent better solution to deal with menhir generated files. *)
  String.starts_with txt ~prefix:"_"
  && (not (String.equal txt "_startpos"))
  && (not (String.equal txt "_endpos"))
  && (not (String.equal txt "_2"))
  && (not (String.equal txt "_tok"))
  && (not (String.equal txt "_v"))
  && (not (String.starts_with txt ~prefix:"___bisect"))
  && (not (String.starts_with txt ~prefix:"__ocaml_lex"))
  && not (String.starts_with txt ~prefix:"_menhir_")
;;

let run info (fallback : Tast_iterator.iterator) =
  let source_file = Utils.source_of_info info in
  (* Match uses by compiler identity so that shadowing cannot trigger an alert.
     For an alias, highlight only its name, not the entire pattern. *)
  let bindings = ref Ident.Map.empty in
  { fallback with
    pat =
      (fun (type k) self (pat : k Typedtree.general_pattern) ->
        (match Utils.pattern_binding pat with
         | Some (id, loc) when is_name_suspicious (Ident.name id) ->
           bindings := Ident.Map.add id loc !bindings
         | _ -> ());
        fallback.pat self pat)
  ; expr =
      (fun self expr ->
        (match expr.exp_desc with
         | Typedtree.Texp_ident (Path.Pident id, _, _)
           when length_of_loc expr.exp_loc = String.length (Ident.name id) ->
           (match Ident.Map.find_opt id !bindings with
            | Some loc when Config.is_lint_enabled lint_id ->
              bindings := Ident.Map.remove id !bindings;
              Collected_lints.add ~loc (report ~loc ~filename:source_file id)
            | _ -> ())
         | _ -> ());
        fallback.expr self expr)
  }
;;
