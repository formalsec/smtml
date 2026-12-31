(declare-const a (Array Int Int))
(assert (= (select (store a (str.len "abc") (str.len "abcd")) (str.len "abc")) 4))
(check-sat)
