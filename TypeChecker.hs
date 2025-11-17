--Name: Rose Rahimi
--Lab6
--I have collaborated on this assignment with Diba Imran

module TypeChecker where
import Grammar
import Lexer

-- Type alias for type environments.

type TypeEnv = [(String,TypeExp)]

-- Function for retrieving types of variables form the environment.

lookup::String -> [(String,a)] -> a
lookup s  []                    = error ("Type " ++ s ++ " not defined in the current environment")
lookup s1 ((s2,t):l) | s1 == s2 = t
lookup s  (_:l)                 = TypeChecker.lookup s l

-- Please complete the definition of typeChecker for the rest of the abstract syntax.
--Operations type rules
typeChecker:: AST -> TypeEnv -> TypeExp
typeChecker (Boolean _) _ = BoolType
typeChecker (Integer _) _ = IntType
typeChecker (Variable s) env = TypeChecker.lookup s env
typeChecker (Plus e1 e2) env = let t1 = typeChecker e1 env 
                                   t2 = typeChecker e2 env                                
                               in  if t1 == IntType 
                                   then if t2 == IntType
                                        then IntType 
                                        else error "TypeChecker: Second argument to plus rule doesn't have a type of Integer"
                                    else error "TypeChecker: First argument to plus rule doesn't have a type of Integer"

typeChecker (Minus e1 e2) env = let t1 = typeChecker e1 env 
                                    t2 = typeChecker e2 env                                
                                in  if t1 == IntType 
                                   then if t2 == IntType
                                        then IntType 
                                        else error "TypeChecker: Second argument to Minus rule doesn't have a type of Integer"
                                    else error "TypeChecker: First argument to Minus rule doesn't have a type of Integer"


typeChecker (Times e1 e2) env = let t1 = typeChecker e1 env 
                                    t2 = typeChecker e2 env                                
                                in  if t1 == IntType 
                                   then if t2 == IntType
                                        then IntType 
                                        else error "TypeChecker: Second argument to Times rule doesn't have a type of Integer"
                                    else error "TypeChecker: First argument to Times rule doesn't have a type of Integer"

typeChecker (Quot e1 e2) env =  let t1 = typeChecker e1 env 
                                    t2 = typeChecker e2 env                                
                                in if t1 == IntType 
                                   then if t2 == IntType
                                        then IntType 
                                        else error "TypeChecker: Second argument to Quot rule doesn't have a type of Integer"
                                   else error "TypeChecker: First argument to Quot rule doesn't have a type of Integer"

typeChecker (Rem e1 e2) env =   let t1 = typeChecker e1 env 
                                    t2 = typeChecker e2 env                                
                                in if t1 == IntType 
                                   then if t2 == IntType
                                        then IntType 
                                        else error "TypeChecker: Second argument to Rem rule doesn't have a type of Integer"
                                   else error "TypeChecker: First argument to Rem rule doesn't have a type of Integer"

typeChecker (And e1 e2) env =   let t1 = typeChecker e1 env 
                                    t2 = typeChecker e2 env                                
                                in if t1 == BoolType 
                                   then if t2 == BoolType
                                        then BoolType 
                                        else error "TypeChecker: Second argument to And rule doesn't have a type of Bool"
                                   else error "TypeChecker: First argument to And rule doesn't have a type of Bool"

-- if the first rule is true the it is all true. Do we still have to check for the second argument in type checker
typeChecker (Or e1 e2) env =    let t1 = typeChecker e1 env 
                                    t2 = typeChecker e2 env                                
                                in if t1 == BoolType 
                                   then if t2 == BoolType
                                        then BoolType 
                                        else error "TypeChecker: Second argument to Or rule doesn't have a type of Bool"
                                   else error "TypeChecker: First argument to Or rule doesn't have a type of Bool"

--Predicates type rules
typeChecker (Equals e1 e2) env =    let t1 = typeChecker e1 env 
                                        t2 = typeChecker e2 env                                
                                    in  if t1 == t2 
                                        then BoolType 
                                        else error "typeChecker: The arguments type for Equals rule doesn't match"

typeChecker (Gt e1 e2) env =    let t1 = typeChecker e1 env 
                                    t2 = typeChecker e2 env                                
                                in  if t1 == t2 
                                    then BoolType 
                                    else error "typeChecker: The arguments type for Gt rule doesn't match"

typeChecker (Lt e1 e2) env =    let t1 = typeChecker e1 env 
                                    t2 = typeChecker e2 env                                
                                in  if t1 == t2 
                                    then BoolType 
                                    else error "typeChecker: The arguments type for Lt rule doesn't match"
                                    
typeChecker (Let x e1 e2) env =  let t1 = typeChecker e1 env 
                                     newEnv = (x, t1) : env  
                                     t2 = typeChecker e2 newEnv 
                                 in t2

typeChecker (If e1 e2 e3) env = let t1 = typeChecker e1 env
                                    t2 = typeChecker e2 env
                                    t3 = typeChecker e3 env
                                 in if t1 == BoolType
                                     then (if t2 == t3 
                                          then t2
                                          else error ("The e2 and e3 types do not match"))
                                     else error ("e1 always needs to be a BoolType")
                                    
typeChecker (Lambda x e1 s typeExp) env = let env1 = (x,s) : env
                                              t = typeChecker e1 env1
                                    in if typeExp == t
                                        then (Arrow s t)
                                        else error ("The types aren't matching")                                    


typeChecker (App e1 e2) env = let (Arrow s t) = typeChecker e1 env
                                  t2 = typeChecker e2 env
                               in if s == t2
                                  then t
                                  else error (" The argument in parameter types doesn't match ")

    





