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
    '('     { TokOpenPar }
    ')'     { TokClosePar }

-- Precedencia: da menor (primeira linha) para a maior (ultima linha)
%nonassoc else
%left '||'
%left '&&'
%nonassoc '==' '<' '>'
%left '+' '-'
%left '*'

%% 

Exp : if Exp then Exp else Exp  { If $2 $4 $6 }
    | Exp '||' Exp              { Or $1 $3 }
    | Exp '&&' Exp              { And $1 $3 }
    | Exp '==' Exp              { Equal $1 $3 }
    | Exp '<' Exp               { Lt $1 $3 }
    | Exp '>' Exp               { Gt $1 $3 }
    | Exp '+' Exp               { Sum $1 $3 }
    | Exp '-' Exp               { Sub $1 $3 }
    | Exp '*' Exp               { Mult $1 $3 }
    | not Atom                  { Not $2 }
    | Atom                      { $1 }

Atom : num                      { Num $1 }
     | true                     { Boolean True }
     | false                    { Boolean False }
     | '(' Exp ')'              { $2 }

{ 
parseError :: [Token] -> a 
parseError _ = error "Erro sintatico!"
}
