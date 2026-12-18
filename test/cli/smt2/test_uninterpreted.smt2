(declare-fun f ((_ FloatingPoint 8 24)) (_ BitVec 32))
(declare-const x (_ FloatingPoint 8 24))
(assert (= (f x) #x0000002a))
; Pin x to +0.0 so that the model is deterministic across z3 versions
; (a free x is assigned an arbitrary value by the solver).
(assert (= x (_ +zero 8 24)))
(assert (not (fp.isNegative x)))
(check-sat)
(get-model)
