Test parsing an empty file:
  $ smtml run test_empty.smt2

Test Bool parsing:
  $ smtml run test_core_true.smt2
  sat
  $ smtml run test_core_const.smt2
  sat
  $ smtml run test_core_binary.smt2
  sat
  $ smtml run test_core_all.smt2
  sat
  sat
  (model
    (w bool false)
    (x bool true)
    (y bool true)
    (z bool true))

Test Int parsing:
  $ smtml run test_lia.smt2
  sat
  sat

Test Real parsing:
  $ smtml run test_lra.smt2
  sat
  (model
    (x real 2.)
    (y real 4.))

Test String parsing:
  $ smtml run test_string_all.smt2
  sat
  (model
    (x str "abcd")
    (y str "a"))

Test BitVector parsing:
  $ smtml run test_bitv_sort.smt2
  $ smtml run test_bitv_const.smt2
  sat
  $ smtml run test_bitv_funs.smt2
  sat
  $ smtml run test_bitv_width.smt2
  sat
  (model
    (x i3 2)
    (y i5 5))

Test Array parsing:
  $ smtml run test_array_sort.smt2
  sat
  $ smtml run test_array_model.smt2
  sat
  (model
    (a (array int int) [1 -> 42; _ -> 7]))

Test FloatingPoint parsing:
  $ smtml run test_fp.smt2
  sat
  $ smtml run test_fp_literals.smt2
  sat
  (model
    (nan_val f32 nan)
    (neg_inf f32 neg_infinity)
    (neg_zero f32 -0.)
    (pos_inf f32 infinity)
    (pos_zero f32 0.))

Tests smt2 with the --from-file argument:
  $ cat <<EOF > test.list
  > test_empty.smt2
  > test_core_all.smt2
  > test_lia.smt2
  > test_lra.smt2
  > test_fp.smt2
  > test_string_all.smt2
  > EOF
  $ smtml run --from-file test.list
  sat
  sat
  (model
    (w bool false)
    (x bool true)
    (y bool true)
    (z bool true))
  sat
  sat
  sat
  (model
    (x real 2.)
    (y real 4.))
  sat
  sat
  (model
    (x str "abcd")
    (y str "a"))

Test Forall and Exists parsing:
  $ smtml run test_forall.smt2
  sat
  $ smtml run test_exists.smt2
  sat

Test implication:
  $ smtml run test_implication.smt2
  sat

Test uninterpreted:
  $ smtml run test_uninterpreted.smt2
  sat
  (model
    (x f32 0.))

Test status tracking:
  $ smtml run test_set_info_status.smt2
  sat
  smtml: internal error, uncaught exception:
         Failure("Expected status: unsat, but solver returned sat")
         Raised at Stdlib.failwith in file "stdlib.ml", line 29, characters 17-33
         Called from Smtml__Interpret.Make.eval in file "src/smtml/interpret.ml", lines 70-71, characters 12-46
         Called from Smtml__Interpret.Make.loop in file "src/smtml/interpret.ml", line 115, characters 8-65
         Called from Dune__exe__Cmd_run.run.run_file in file "src/bin/cmd_run.ml", lines 56-57, characters 12-53
         Called from Stdlib__List.fold_left in file "list.ml", line 125, characters 24-34
         Called from Dune__exe__Cmd_run.run in file "src/bin/cmd_run.ml", line 110, characters 14-54
         Called from Cmdliner_term.app.(fun) in file "cmdliner_term.ml", line 22, characters 19-24
         Called from Cmdliner_eval.run_parser in file "cmdliner_eval.ml", line 41, characters 7-16
  [125]

  $ smtml run --no-strict-status test_set_info_status.smt2
  sat
  smtml: [ERROR] Expected status: unsat, but solver returned sat

Test SMT-LIB bitvector shifts (not reduced modulo the width):
  $ smtml run test_bv_shifts.smt2
  unsat

Test SMT-LIB fp.min/fp.max return the non-NaN operand:
  $ smtml run test_fp_minmax.smt2
  unsat

Operators whose result type differs from their operand type (e.g. str.len
returns Int but stays a String-theory operation internally). The
uninterpreted-function and array cases must also work without constant
folding, i.e. with --no-simpls:
  $ smtml run test_str_len_uninterpreted.smt2
  sat
  sat
  sat
  $ smtml run --no-simpls test_str_len_uninterpreted.smt2
  sat
  sat
  sat
  $ smtml run test_str_len_neg.smt2
  sat
  $ smtml run --no-simpls test_str_len_neg.smt2
  sat
  $ smtml run test_str_len_arith.smt2
  sat
  sat
  sat
  $ smtml run --no-simpls test_str_len_arith.smt2
  sat
  sat
  sat
  $ smtml run test_str_len_array.smt2
  sat
  $ smtml run --no-simpls test_str_len_array.smt2
  sat
