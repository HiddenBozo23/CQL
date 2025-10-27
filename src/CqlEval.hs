module CqlEval where

import Grammar
import qualified Data.Map as Map  -- IN THE 'containers' PACKAGE
import System.IO.Error (isDoesNotExistError)
import Control.Exception (catch)
import Data.Char (isSpace)
import Data.List
import Data.Ord (comparing)


-- DATA TYPES DEFINED IN GRAMMAR
--data Expr = Load String String
--          | Join [String] String
--          | Fetch [ColumnString] String (Maybe Condition) String
--          | Update [(Int, ColumnString)] String (Maybe Condition) String
--          | DeleteFrom String Condition
--          | DropColumn [Int] String
--          | Output String
--          | Dump String String
--          deriving (Show, Eq)

--data ColumnString = CSColumn Int
--                  | CSString String
--                  deriving (Show, Eq)

--data Condition = Not Condition
--               | And Condition Condition
--               | Or Condition Condition
--               | Equals Int ColumnString
--               | Grouped Condition
--               deriving (Show, Eq)

--types used in evaluation
type Row = Map.Map Integer String  -- Map.lookup int Row -> Maybe String
type Table = Map.Map String [Row]

getTableByName :: [Table] -> String -> Table
getTableByName ts t =
    case lookupTable ts t of
        Just table -> table
        Nothing    -> error ("Error: table " ++ t ++ " is not defined.")

lookupTable :: [Table] -> String -> Maybe Table
lookupTable ts n = foldr (\t acc -> if Map.member n t then Just t else acc) Nothing ts

-- for lexographic sorting, use whenever a new table has beeen made
sortTable :: Table -> Table
sortTable table = Map.map sortRows table
  where
    sortRows :: [Row] -> [Row]
    sortRows = sortOn rowValues

    rowValues :: Row -> [String]
    rowValues row =
      let maxKey = if null (Map.keys row) then -1 else maximum (Map.keys row)
      in [Map.findWithDefault "" i row | i <- [0 .. maxKey]]

removeDuplicates :: (Eq a) => [a] -> [a]
removeDuplicates = nub

-- wraper function for cleaner use outside of module (returns IO cause it has side effects)
eval :: [Expr] -> IO [Table]
eval xs = eval1 xs []

-- le function, just a case breakdown leading to corresponding actions to take
eval1 :: [Expr] -> [Table] -> IO [Table]
eval1 [] ts = return ts
eval1 (x:xs) ts = case x of
    Load f t -> do
        newTable <- loadTable f t
        if not $ uniformRowLengths newTable
            then error ("Error: Inconsistent row lengths in CSV file: " ++ f)
            else eval1 xs (sortTable newTable : ts)
    Join tables table -> do
        let newTable = joinTable (map (getTableByName ts) tables) table
        eval1 xs (replaceTable table newTable ts)
    Fetch dist cols ti con to lim -> do
        let table = getTableByName ts ti
            rows = concat (Map.elems table)
            frows = maybe rows (\c -> filter (evalCondition c) rows) con
            srows = map (selectColumns cols) frows
            drows = if dist then removeDuplicates srows else srows
            lrows = maybe drows (`take` drows) lim
            newTable = Map.singleton to lrows
        eval1 xs (replaceTable to newTable ts)
    Update as ti con to -> do
        let table = getTableByName ts ti
            updatedRows = map (updateRow as con) (concat (Map.elems table))
            newTable = Map.singleton to updatedRows
        eval1 xs (replaceTable to newTable ts)
    DeleteFrom t con -> do
        let table = getTableByName ts t
            newRows = filter (not . evalCondition con) (concat (Map.elems table))
            newTable = Map.singleton t newRows
        eval1 xs (replaceTable t newTable ts)
    DropColumn cs t -> do
        let table = getTableByName ts t
            newTable = dropColumn (map toInteger cs) table
        eval1 xs (replaceTable t newTable ts)
    DropTable t -> do
        let newTables = filter (not . Map.member t) ts
        eval1 xs newTables
    Output t -> do
        let table = getTableByName ts t
        outputTable table
        eval1 xs ts
    Dump t fo -> do
        let table = getTableByName ts t
        writeFile fo (intercalate "\n" (map toCSV (concat (Map.elems table))))
        eval1 xs ts

-- helper functs
evalCondition :: Condition -> Row -> Bool
evalCondition con r = case con of
    Not c -> not (evalCondition c r)
    And c1 c2 -> evalCondition c1 r && evalCondition c2 r
    Or c1 c2 -> evalCondition c1 r || evalCondition c2 r
    Equals i cs ->
        let lhs = Map.findWithDefault "" (toInteger i) r
            rhs = case cs of
                CSColumn j -> Map.findWithDefault "" (toInteger j) r
                CSString s -> s
        in lhs == rhs
    Grouped c -> evalCondition c r


replaceTable :: String -> Table -> [Table] -> [Table]
replaceTable n t ts =
    sortTable t : filter (not . Map.member n) ts

-- loading
loadTable :: String -> String -> IO Table
loadTable f t = do
    result <- catch (readFile f) handleError
    let rows = map parseRow (newLineSplitLines result)
    --mapM_ print rows  --debug
    let table = Map.singleton t rows
    return table
  where
    handleError e
      | isDoesNotExistError e = do
        putStrLn ("Error: file " ++ f ++ " not found.")
        ioError e
      | otherwise = ioError e
    parseRow :: String -> Row
    parseRow "" = Map.singleton 0 ""  -- for newline characters
    parseRow l = Map.fromList $ zip [0..] (map trim (splitCSV l))

trim :: String -> String
trim = f . f
   where f = reverse . dropWhile isSpace

splitCSV :: String -> [String]
splitCSV s = go s []
  where
    go "" acc = reverse ("" : acc)  -- handles trailing comma
    go str acc =
      let (field, rest) = break (== ',') str
      in case rest of
          []      -> reverse (field : acc)
          (_:rs)  -> go rs (field : acc)

newLineSplitLines :: String -> [String]
newLineSplitLines "" = []
newLineSplitLines s = 
    let ls = lines s
    in if not (null s) && last s == '\n'
        then ls ++ [""]
        else ls

uniformRowLengths :: Table -> Bool
uniformRowLengths table =
    case map Map.size (concat (Map.elems table)) of
        [] -> True  -- empty table = trivially uniform
        (x:xs) -> all (== x) xs

--joining
joinTable :: [Table] -> String -> Table
joinTable ts t = Map.singleton t (cartesianProduct (map getRows ts))

getRows :: Table -> [Row]
getRows = concat . Map.elems

cartesianProduct :: [[Row]] -> [Row]
cartesianProduct [] = []
cartesianProduct [rs] = rs
cartesianProduct (rs1:rs2:rss) =
    [Map.union r1 (Map.mapKeys ( + toInteger (Map.size r1) ) r2) | r1 <- rs1, r2 <- cartesianProduct(rs2:rss)]

--fetching
selectColumns :: [ColumnString] -> Row -> Row
selectColumns cs r = Map.fromList $ zip [0..] (map (evalCol r) cs)

evalCol r cs = case cs of
    CSColumn i ->
        let key = toInteger i
        in case Map.lookup key r of
            Just val -> val
            Nothing  -> error ("Error: Column index " ++ show i ++ " does not exist in row " ++ show r)
    CSString s -> s




-- updating
updateRow :: [(Int, ColumnString)] -> Maybe Condition -> Row -> Row
updateRow as con r = case con of
    Nothing -> applyAll as r
    Just cond -> case evalCondition cond r of 
        True -> applyAll as r
        False -> r
  where 
    applyAll :: [(Int, ColumnString)] -> Row -> Row
    applyAll as r = foldl (\r' (i, cs) -> Map.insert (toInteger i) (evalCol r cs) r') r as

--dropping column
dropColumn :: [Integer] -> Table -> Table
dropColumn cs t = Map.map (map (dropCols cs)) t
  where 
    dropCols :: [Integer] -> Row -> Row
    dropCols cs r = Map.fromList $ zip [0..] (map snd dropped)  -- need to remap to new indexes cause some have been dropped
      where
        dropped = filter (\(k, _) -> fromInteger k `notElem` cs) (Map.toAscList r)

--outputting
outputTable :: Table -> IO ()
outputTable t = do
    let rows = concat (Map.elems t)
    mapM_ (putStrLn . toCSV) rows

toCSV :: Row -> String
toCSV r = concatMap (\(i, v) -> v ++ if i == (toInteger (Map.size r) - 1) then "" else ",") (Map.toAscList r)