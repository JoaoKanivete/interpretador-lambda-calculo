{
module Parser where
import Lexer 
}

%name parser
%tokentype { Token }
%error { parseError }

%token 
    num     { TokNum $$ }
    var     { TokVar $$ }
    true    { TokTrue }
    false   { TokFalse }
    if      { TokIf }
    then    { TokThen }
    else    { TokElse }
    let     { TokLet }
    in      { TokIn }
    lam     { TokLam }
    tint    { TokTInt }
    tbool   { TokTBool }
    nil     { TokNil }
    head    { TokHead }
    tail    { TokTail }
    isnil   { TokIsNil }
    '+'     { TokSum }
    '-'     { TokSub }
    '*'     { TokMult }
    '=='    { TokEqual }
    '<'     { TokLess }
    '>'     { TokGreater }
    '&&'    { TokAnd }
    '||'    { TokOr }
    '!'     { TokNot }
    '->'    { TokArrow }
    ':'     { TokColon }
    '='     { TokAssign }
    '::'    { TokCons }
    '('     { TokOpenPar }
    ')'     { TokClosePar }
    '['     { TokOpenBr }
    ']'     { TokCloseBr }

%% 

-- A gramatica e dividida em niveis (do que liga menos ao que liga mais),
-- o que resolve a precedencia e a associatividade sem conflitos.

Exp   : let var '=' Exp in Exp        { Let $2 $4 $6 }
      | lam var ':' Type '->' Exp     { Lam $2 $4 $6 }
      | if Exp then Exp else Exp      { If $2 $4 $6 }
      | OrE                           { $1 }

OrE   : OrE '||' AndE                 { Or $1 $3 }
      | AndE                          { $1 }

AndE  : AndE '&&' RelE                { And $1 $3 }
      | RelE                          { $1 }

RelE  : ConsE '==' ConsE              { Equal $1 $3 }
      | ConsE '<' ConsE               { Less $1 $3 }
      | ConsE '>' ConsE               { Greater $1 $3 }
      | ConsE                         { $1 }

-- '::' e associativo a direita: 1 :: 2 :: nil[Int] = 1 :: (2 :: nil[Int])
ConsE : AddE '::' ConsE               { Cons $1 $3 }
      | AddE                          { $1 }

AddE  : AddE '+' MulE                 { Sum $1 $3 }
      | AddE '-' MulE                 { Sub $1 $3 }
      | MulE                          { $1 }

MulE  : MulE '*' UnE                  { Mult $1 $3 }
      | UnE                           { $1 }

UnE   : '!' UnE                       { Not $2 }
      | AppE                          { $1 }

AppE  : AppE Atom                     { App $1 $2 }
      | head Atom                     { Head $2 }
      | tail Atom                     { Tail $2 }
      | isnil Atom                    { IsNil $2 }
      | Atom                          { $1 }

Atom  : num                           { Num $1 }
      | true                          { Boolean True }
      | false                         { Boolean False }
      | var                           { Var $1 }
      | nil '[' Type ']'              { Nil $3 }
      | '(' Exp ')'                   { $2 }

Type  : tint                          { TInt }
      | tbool                         { TBool }
      | '(' Type '->' Type ')'        { TFun $2 $4 }
      | '[' Type ']'                  { TList $2 }

{ 
parseError :: [Token] -> a 
parseError _ = error "Erro sintatico!"
}
