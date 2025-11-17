{
-- Rose Rahimi
-- CMSC 305, Lab 5
-- Due: Friday, November 8

module Grammar where
import Lexer
}

%name parseHasquelito
%tokentype {Token}
%error {parserError}

%token
     Booltype {BOOL}
     bool {BOOLVAL $$}
     int {INTVAL $$}
     let {LET}
     if {IF}
     then {THEN}
     else {ELSE}
     lam {LAMBDA}
    '&&' {AND}
    '||' {OR}
    '=' {BIND}
     in  {IN}
    '+' {PLUS}
    '-' {MINUS}
    '*' {TIMES}
    'quot' {QUOT}
    'rem' {REM}
    '==' {EQUALS}
    '<=' {LTEQ}
    '>=' {GTEQ}
    '/=' {NOTEQ}
    '<' {Lexer.LT}
    '>' {Lexer.GT}
    '->' {ARROW}
    '::' {COLONS}
    '(' {LPAREN}
    ')' {RPAREN}
     inttype {INT}
     var {VAR $$}

%nonassoc in let '=' if then else rem
%left ')'
%right lam '::' '->'
%left '&&' '||'
%nonassoc '==' '<=' '>=' '<' '>' '/=' 
%left NEG
%left '+' '-' 
%nonassoc Minus_Minus Minus_Plus
%left '*' 
%nonassoc Minus_Times
%left NEGE
%left bool int '(' 
%nonassoc var
%left APP
%left 'rem' 'quot' 
%%
   
AST : int                  {Integer $1}
    | bool                 {Boolean $1}
    | let var '=' AST in AST {Let $2 $4 $6}
    | if AST then AST else AST    {If $2 $4 $6}
    | '(' lam var '->' AST ')' '::' TypeExp '->' TypeExp    {Lambda $3 $5 $8 $10}
    | AST AST %prec APP      {App $1 $2}
    | '-' AST %prec NEG      {Minus (Integer 0) ($2)}
    | AST '-' '-' AST  %prec NEGE   {error "Invalid usage of double minus"}
    | AST '&&' AST           {And $1 $3}
    | AST '||' AST           {Or $1 $3}
    | AST '+' AST            {Plus $1 $3}
    | AST '-' AST            {Minus $1 $3}
    | AST '*' AST            {Times $1 $3}
    | 'quot' AST AST         {Quot $2 $3}
    | 'rem' AST AST          {Rem $2 $3}
    | AST '==' AST           {Equals $1 $3}
    | AST '>=' AST           {Or (Gt $1 $3) (Equals $1 $3)}
    | AST '<=' AST           {Or (Lt $1 $3) (Equals $1 $3)}
    | AST '/=' AST           {App (Variable "not")(Equals $1 $3)}
    | AST '>' AST            {Gt $1 $3}
    | AST '<' AST            {Lt $1 $3}
    | '(' AST ')'            {$2}
    | var                    {Variable $1}
    | '-' AST '-' AST %prec Minus_Minus        {Minus (Minus (Integer 0) $2) $4}       
    | '-' AST '+' AST %prec Minus_Plus         {Plus (Minus (Integer 0) $2) $4}
    | '-' AST '*' AST %prec Minus_Times        {Times (Minus (Integer 0) $2) $4}
   

    

TypeExp : Booltype  {BoolType}
        | inttype   {IntType} 
        | TypeExp '->' TypeExp {Arrow $1 $3}
        | '(' TypeExp ')'  {$2}

{

parserError:: [Token] -> a
parserError _ = error "Parse Error"

data AST = Boolean Bool
         | Integer Int
         | Let String AST AST
         | If AST AST AST
         | Lambda String AST TypeExp TypeExp
         | App AST AST
         | And AST AST
         | Or AST AST 
         | Plus AST AST
         | Minus AST AST
         | Times AST AST
         | Quot AST AST
         | Rem AST AST
         | Equals AST AST
         | Gt AST AST
         | Lt AST AST
         | Variable String
         deriving (Eq,Show)

data TypeExp = BoolType
             | IntType
             | Arrow TypeExp TypeExp
             deriving (Eq,Show)
}
