import AST

ast = Seq (Seq (Seq Skip Skip) (Seq (Seq (Let "a" (Const 1)) (Seq (Let "b" (Const 1)) Skip)) (Seq (Seq (Let "c" (Plus (Var "a") (Var "b"))) (Seq (Seq (Let "a" (Var "c")) Skip) 
(Seq (Let "b" (TSeq (Let "c" (Plus (Varimes (Var "a") (Const 2))) (Let "d" (Var "b"))))) (Let "x" (Var "d"))))) (Seq (Seq (Let "a" ())) (Let "d" (Var "b"))Const 2)) (Seq (Let "b" (Const 2)) Skip)) 
(Seq (Seq (Let "c" (Plus (Var "a") (Var "b"))) (Seq (Seq (Let "c" (Plus (V (Seq (Let "a" (Var "c")) Skip) (Seq (Let "b" (Times (Var "a") (Const 2))) (Let "d" (Var "b") 2))) (Let "d" (Var "b")))) (Let "y" (Var "d")))))))

