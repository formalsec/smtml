(set-logic QF_FP)
(declare-const x (_ FloatingPoint 8 24))
(declare-const y (_ FloatingPoint 11 53))
(assert (not (fp.isNaN x)))
(assert (not (fp.isNaN y)))
; SMT-LIB fp.min/fp.max return the non-NaN operand when exactly one operand is
; NaN (unlike Wasm, which propagates NaN).
(assert (fp.isNaN (fp.min (_ NaN 8 24) x)))
(assert (fp.isNaN (fp.max x (_ NaN 8 24))))
(assert (fp.isNaN (fp.min (_ NaN 11 53) y)))
(check-sat)
(exit)
