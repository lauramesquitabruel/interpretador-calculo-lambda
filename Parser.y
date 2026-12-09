{
module Parser where
import Lexer 
}

%name parser
%tokentype { Token }
%error { parseError }

%token 
    num     { TokNum $$ }
    true    { TokTrue }
    false   { TokFalse }
    var     { TokVar $$ }
    '+'     { TokSum }
    '-'     { TokSub }
    '*'     { TokMult }
    '&&'    { TokAnd }
    '||'    { TokOr }
    not     { TokNot }
    '=='    { TokEqual }
    '<'     { TokLt }
    '>'     { TokGt }
    if      { TokIf }
    then    { TokThen }
    else    { TokElse }
    let     { TokLet }
    in      { TokIn }
    '='     { TokAssign }
    lam     { TokLam }
    '.'     { TokDot }
    ':'     { TokColon }
    '->'    { TokArrow }
    Int     { TokTInt }
    Bool    { TokTBool }
    nil     { TokNil }
    '::'    { TokCons }
    head    { TokHead }
    tail    { TokTail }
    isnil   { TokIsNil }
    '['     { TokOpenBracket }
    ']'     { TokCloseBracket }
    '('     { TokOpenPar }
    ')'     { TokClosePar }

-- Precedencia: da menor (primeira linha) para a maior (ultima linha)
%nonassoc else '.' in
%left '||'
%left '&&'
%nonassoc '==' '<' '>'
%right '::'
%left '+' '-'
%left '*'

%% 

Exp : lam var ':' Type '.' Exp  { Lam $2 $4 $6 }
    | if Exp then Exp else Exp  { If $2 $4 $6 }
    | let var '=' Exp in Exp    { Let $2 $4 $6 }
    | Exp '||' Exp              { Or $1 $3 }
    | Exp '&&' Exp              { And $1 $3 }
    | Exp '==' Exp              { Equal $1 $3 }
    | Exp '<' Exp               { Lt $1 $3 }
    | Exp '>' Exp               { Gt $1 $3 }
    | Exp '::' Exp              { Cons $1 $3 }
    | Exp '+' Exp               { Sum $1 $3 }
    | Exp '-' Exp               { Sub $1 $3 }
    | Exp '*' Exp               { Mult $1 $3 }
    | not Atom                  { Not $2 }
    | head Atom                 { Head $2 }
    | tail Atom                 { Tail $2 }
    | isnil Atom                { IsNil $2 }
    | App                       { $1 }

-- Aplicacao de funcao: justaposicao, associativa a esquerda (f x y = (f x) y)
App : App Atom                  { App $1 $2 }
    | Atom                      { $1 }

Atom : num                      { Num $1 }
     | true                     { Boolean True }
     | false                    { Boolean False }
     | var                      { Var $1 }
     | nil '[' Type ']'         { Nil $3 }
     | '(' Exp ')'              { $2 }

-- Tipos: a seta e associativa a direita (Int -> Int -> Int = Int -> (Int -> Int))
Type : BaseType '->' Type       { TFun $1 $3 }
     | BaseType                 { $1 }

BaseType : Int                  { TInt }
         | Bool                 { TBool }
         | '[' Type ']'         { TList $2 }
         | '(' Type ')'         { $2 }

{ 
parseError :: [Token] -> a 
parseError _ = error "Erro sintatico!"
}
