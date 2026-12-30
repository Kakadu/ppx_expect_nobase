open Ppxlib
open Ast_pattern

(* Match a [value_binding] on its pattern and expression, ignoring any
   type constraint and rejecting attributes.

   This is [Ast_pattern.value_binding] with [~constraint_:drop] on
   ppxlib >= 0.36, and without the [~constraint_] argument on older
   ppxlib (where the constraint is folded into the pattern instead).
   Building it from [of_func]/[to_func] instead of calling
   [Ast_pattern.value_binding] directly avoids having to select
   between two implementations at the dune level, which previously
   required running an executable linked against ppxlib to detect
   its version and created a dependency cycle when ppxlib was
   vendored in the same workspace.  Detecting the version with
   [%{version:ppxlib}] instead would not work either: vendored
   ppxlib <= 0.36 has no [version] in its [dune-project], so the
   variable expands to the empty string. *)
let value_binding ~pat ~expr =
  of_func (fun ctx loc vb k ->
    assert_no_attributes vb.pvb_attributes;
    let k = to_func pat ctx loc vb.pvb_pat k in
    to_func expr ctx loc vb.pvb_expr k)
;;
