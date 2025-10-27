{
module Grammar where
import Lexer
}

%name parseTokens
%tokentype { PosnToken }

%error { parseError }

%token
  load        { PT _ TokenLoad } 
  into        { PT _ TokenInto } 
  join        { PT _ TokenJoin } 
  fetch       { PT _ TokenFetch } 
  distinct    { PT _ TokenDistinct }
  from        { PT _ TokenFrom } 
  limit       { PT _ TokenLimit }
  update      { PT _ TokenUpdate } 
  where       { PT _ TokenWhere } 
  deleteFrom  { PT _ TokenDeleteFrom } 
  dropColumn  { PT _ TokenDropColumn } 
  dropTable   { PT _ TokenDropTable } 
  dump        { PT _ TokenDump } 
  output      { PT _ TokenOutput } 

  not         { PT _ TokenNot } 
  and         { PT _ TokenAnd } 
  or          { PT _ TokenOr } 
  openBracket { PT _ TokenOpenBracket } 
  closeBracket{ PT _ TokenCloseBracket } 

  file        { PT _ (TokenFile $$) }  
  table       { PT _ (TokenTable $$) }
  string      { PT _ (TokenString $$) }
  column      { PT _ (TokenColumn $$) }
  equals      { PT _ TokenEquals }

%left or
%left and
%nonassoc not

%%

Prog : Exp Prog            { $1 : $2 }
     | Exp                 { [$1] }

Exp : load file into table                                                                { Load $2 $4 }
    | join Tables into table                                                              { Join $2 $4 }
    | fetch MaybeDistinct ColumnStrings from table MaybeWhere into table MaybeLimit       { Fetch $2 $3 $5 $6 $8 $9 }
    | update ColumnAssignments from table MaybeWhere into table                           { Update $2 $4 $5 $7 }
    | deleteFrom table where Conditions                                                   { DeleteFrom $2 $4 }
    | dropColumn Columns from table                                                       { DropColumn $2 $4 }
    | dropTable table						                                                          { DropTable $2 }
    | output table                                                                        { Output $2 }
    | dump table into file                                                                { Dump $2 $4 }

Tables : table Tables       { $1 : $2 }
       | table              { [$1] }

ColumnStrings : ColumnString ColumnStrings  { $1 : $2 }
              | ColumnString                { [$1] }

ColumnString : column       { CSColumn $1 }
             | string       { CSString $1 }

MaybeDistinct : distinct    { True }
              |             { False }

MaybeWhere : where Conditions { Just $2 }
           |                  { Nothing }

MaybeLimit : limit column     { Just $2 }
           |                  { Nothing }

ColumnAssignments : ColumnAssignment ColumnAssignments { $1 : $2 }
                  | ColumnAssignment                  { [$1] }

ColumnAssignment : column equals ColumnString { ($1, $3) }

Columns : column Columns   { $1 : $2 }
        | column           { [$1] }

Conditions : not Conditions                         { Not $2 }
           | Conditions and Conditions              { And $1 $3 }
           | Conditions or Conditions               { Or $1 $3 }
           | openBracket Conditions closeBracket    { Grouped $2 }
           | Condition                              { $1 }

Condition : column equals ColumnString     { Equals $1 $3 }

{

parseError :: [PosnToken] -> a
parseError ts = error $ "Unexpected token near line " ++ show ln ++ ": " ++ near
  where
    PT p tok = head ts
    AlexPn _ ln _ = p
    near = show tok

data Expr = Load String String
          | Join [String] String
          | Fetch Bool [ColumnString] String (Maybe Condition) String (Maybe Int)
          | Update [(Int, ColumnString)] String (Maybe Condition) String
          | DeleteFrom String Condition
          | DropColumn [Int] String
	        | DropTable String
          | Output String
          | Dump String String
          deriving (Show, Eq)

data ColumnString = CSColumn Int
                  | CSString String
                  deriving (Show, Eq)

data Condition = Not Condition
               | And Condition Condition
               | Or Condition Condition
               | Equals Int ColumnString
               | Grouped Condition
               deriving (Show, Eq)
}
