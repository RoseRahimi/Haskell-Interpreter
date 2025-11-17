--Name: Rose Rahimi
--Lab 7
--20/12/2024


module Main where
import TypeChecker
import Grammar
import Lexer

type OpEnv = [(String,AST)]

-- (remove_var x sigma) computes sigma_x.

remove_var:: String -> OpEnv -> OpEnv
remove_var x [] = []
remove_var x ((y,_):env) | x == y =
    remove_var x env
remove_var x ((y,ast):env) =
    (y,ast) : remove_var x env

-- Substitute an AST for a variable in an AST.

subst_var:: String -> AST -> AST -> AST
subst_var _ _ (Boolean b) = Boolean b
subst_var _ _ (Integer n) = Integer n
subst_var x e (Variable v) | x == v = e
subst_var x e (Variable v) = Variable v
subst_var x e (Plus ast1 ast2) =
    Plus (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (Minus ast1 ast2) =
    Minus (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (Times ast1 ast2) =
    Times (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (Rem ast1 ast2) =
    Rem (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (Quot ast1 ast2) =
    Quot (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (And ast1 ast2) =
    And (subst_var x e ast1) (subst_var x e ast2)
--subst_var x e (Not ast) =
--    Not (subst_var x e ast)
subst_var x e (Or ast1 ast2) =
    Or (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (Equals ast1 ast2) =
    Equals (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (Lt ast1 ast2) =
    Lt (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (Gt ast1 ast2) =
    Gt (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (App ast1 ast2) =
    App (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (If ast1 ast2 ast3) =
    If (subst_var x e ast1) (subst_var x e ast2) (subst_var x e ast3)
subst_var x e (Let y ast1 ast2) | y == x =
    Let y (subst_var x e ast1) ast2
subst_var x e (Let y ast1 ast2) =
    Let y (subst_var x e ast1) (subst_var x e ast2)
subst_var x e (Lambda y ast t1 t2) | x == y =
    Lambda y ast t1 t2
subst_var x e (Lambda y ast t1 t2) =
    Lambda y (subst_var x e ast) t1 t2

-- Treat an environment as a variable substitution.

subst:: OpEnv -> AST -> AST
subst [] ast = ast
subst ((x,e):env) ast =
    subst env (subst_var x e ast)

-- Please complete the definition of interpreter.

interpreter:: AST -> OpEnv -> AST
interpreter (Boolean b) _ = Boolean b
interpreter (Integer n) _ = Integer n
interpreter (Variable v) env =
    let
        e = TypeChecker.lookup v env
    in
        interpreter e env
interpreter (Plus e1 e2) env = let (Integer t1) = interpreter e1 env
                                   (Integer t2) = interpreter e2 env
                               in Integer (t1 + t2)
                               
interpreter (Minus e1 e2) env = let (Integer t1) = interpreter e1 env
                                    (Integer t2) = interpreter e2 env
                               in Integer (t1 - t2)

interpreter (Times e1 e2) env = let (Integer t1) = interpreter e1 env
                                    (Integer t2) = interpreter e2 env
                               in Integer (t1 * t2)


interpreter (Quot e1 e2) env = let (Integer t1) = interpreter e1 env
                                   (Integer t2) = interpreter e2 env
                               in Integer (quot t1 t2)

interpreter (Rem e1 e2) env = let (Integer t1) = interpreter e1 env
                                  (Integer t2) = interpreter e2 env
                               in Integer (rem t1  t2)

interpreter (And e1 e2) env = let (Boolean t1) = interpreter e1 env
                                  (Boolean t2) = interpreter e2 env
                               in Boolean (t1 && t2)

interpreter (Or e1 e2) env = let (Boolean t1) = interpreter e1 env
                                 (Boolean t2) = interpreter e2 env
                              in Boolean (t1 || t2)

interpreter (Equals e1 e2) env = let  t1 = interpreter e1 env
                                      t2 = interpreter e2 env
                                 in Boolean (t1 == t2)

interpreter (Gt e1 e2) env = let (Integer t1) = interpreter e1 env
                                 (Integer t2) = interpreter e2 env
                              in Boolean (t1 > t2)

interpreter (Lt e1 e2) env = let (Integer t1) = interpreter e1 env
                                 (Integer t2) = interpreter e2 env
                              in Boolean (t1 < t2)

interpreter (If e1 e2 e3) env = let t1 = interpreter e1 env  
                                in if t1 == Boolean True
                                   then interpreter e2 env 
                                   else if t1 == Boolean False
                                        then interpreter e3 env
                                        else error "Condition in If must evaluate to Boolean"

interpreter (Let x e1 e2) env = interpreter e2 ((x,e1): env)


interpreter (Lambda x body e1 e2) env = Lambda x (subst (remove_var x env) body) e1 e2

interpreter (App e1 e2) env = let Lambda x body t1 t2 = interpreter e1 env
                                  in interpreter body ((x, subst env e2) : env) 



main = do
  s <- getContents
  let ast = parseHasquelito (scanTokens s)
  let t = typeChecker ast [("not", Arrow BoolType BoolType)]
  let val = interpreter ast [("not",Lambda "b" (If (Variable "b") (Boolean False) (Boolean True)) BoolType BoolType)]
  print (ast,t,val)  
