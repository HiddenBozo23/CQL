{
module Lexer where

}

%wrapper "posn"

-- macros
$white     = [\ \t\n\r]
$digit     = 0-9
$alpha     = [a-zA-Z]

tokens :-

  "--"[^\n]*                       ;
  $white+                          ;

  "LOAD"                           { \pos _ -> PT pos TokenLoad }
  "INTO"                           { \pos _ -> PT pos TokenInto }
  "JOIN"                           { \pos _ -> PT pos TokenJoin }
  "FETCH"                          { \pos _ -> PT pos TokenFetch }
  "DISTINCT"                       { \pos _ -> PT pos TokenDistinct }
  "FROM"                           { \pos _ -> PT pos TokenFrom }
  "LIMIT"                          { \pos _ -> PT pos TokenLimit}
  "UPDATE"                         { \pos _ -> PT pos TokenUpdate}
  "WHERE"                          { \pos _ -> PT pos TokenWhere }
  "DELETE_FROM"                    { \pos _ -> PT pos TokenDeleteFrom }
  "DROP_COLUMN"                    { \pos _ -> PT pos TokenDropColumn }
  "DROP_TABLE"                     { \pos _ -> PT pos TokenDropTable }
  "DUMP"                           { \pos _ -> PT pos TokenDump }
  "OUTPUT"                         { \pos _ -> PT pos TokenOutput }

  "="                              { \pos _ -> PT pos TokenEquals }
  "NOT"                            { \pos _ -> PT pos TokenNot }
  "AND"                            { \pos _ -> PT pos TokenAnd }
  "OR"                             { \pos _ -> PT pos TokenOr }
  "("                              { \pos _ -> PT pos TokenOpenBracket }
  ")"                              { \pos _ -> PT pos TokenCloseBracket }

  $alpha+\.csv                     { \pos str -> PT pos (TokenFile str) }
  $alpha+                          { \pos str -> PT pos (TokenTable str) }
  \'[^\']*\'                       { \pos str -> PT pos (TokenString (init (tail str))) }
  $digit+                          { \pos str -> PT pos (TokenColumn (read str)) }

{

data PosnToken = PT AlexPosn Token deriving (Show, Eq)

data Token
  = TokenLoad 
  | TokenInto 
  | TokenJoin 
  | TokenFetch 
  | TokenDistinct
  | TokenFrom 
  | TokenLimit
  | TokenUpdate 
  | TokenWhere 
  | TokenDeleteFrom 
  | TokenDropColumn 
  | TokenDropTable 
  | TokenDump 
  | TokenOutput 
  
  | TokenNot 
  | TokenAnd 
  | TokenOr 
  | TokenOpenBracket 
  | TokenCloseBracket 
  | TokenFile String 
  | TokenTable String 
  | TokenString String 
  | TokenColumn Int 
  | TokenEquals 

  deriving (Show, Eq)
}
