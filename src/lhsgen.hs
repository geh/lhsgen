module Main (main)

where

import System.Random(StdGen,randomR,newStdGen)
import Control.Monad.State(get,put,State,evalState)
import Control.Monad(unless)
import System.Console.CmdArgs
   ( summary, (+=), cmdArgs_ )
import Data.List (intercalate)

import Params

data Formula
    = Fprop {- Player -} Int
    | Fnot  Formula
    | For  [Formula]
    | Fbox Int Formula -- TODO : Int ---> Player
--  | TODO Nabla
   deriving Show

-- data Player = H | S deriving (Eq, Show)

data Shape = Shp Int [Shape] deriving Show

main :: IO ()
main = do params <- cmdArgs_ $ defaultParams += summary header
          runWithParams params

runWithParams :: Params -> IO ()
runWithParams params =
   do unless (hidesummary params) $ putStrLn $ "Setting the following parameters:\n" ++ show params
      frmList <- evalState (generateFormulaList (numinst params) params) `fmap` newStdGen
      let name = getName params
      writeList name (numinst params) frmList

getName :: Params -> String
getName params
 = "lhscnf" ++
    "C"  ++ show (numclauses params) ++ "-" ++
    "S"  ++ (csize params)           ++ "-" ++
    "GD" ++ show (gdepth params)     ++ "-" ++
    "NP" ++ show (pvars params)


header :: String
header = unlines ["lhsgen - Logic of Hide and Seek formulas random generator"]

{- choose: Given

   - a list of natural numbers l
   - an integer n in [1:100]

returns the index in l corresponding to n, when we consider l
as a probability distribution and n is a random number -}

choose :: [Int] -> Int -> Int
choose l n =
    let select arg@(what,idx) here
          | what<=0    = arg
          | here>=what = (0,idx)
          | otherwise  = (what-here,idx+1)
        maxProb = sum l
        indexValue = ceiling $ fromIntegral (n * maxProb) * (0.01::Double)
    in
        snd $ foldl select (indexValue,1) l

{- genShape: Given the number of disjuncts wanted,
                   the remaining depth to go,
                   and the current set of parameters,
it returns a list of structures (shapes) containing
                   - the number of atoms
           - a list of arguments for operators (also shapes) -}
genShape:: Int -> Int -> Params -> State StdGen [Shape]
genShape 0 _ _ = return []
genShape n 0 p =
      do r <- nextR
         let numDisj = choose (read $ csize p) r
         rest <- genShape (n-1) 0 p
         return $ (Shp numDisj []):rest
genShape n maxdepth p =
    do r <- nextR
       r2 <- nextR
       let numDisj = choose (read $ csize p) r
       let pc = fromIntegral (pop p * numDisj) * (0.01::Double)
       let floorpc = floor pc
       let ceilingpc = ceiling pc
       let numProps = if floorpc == ceilingpc || ((fromIntegral r2 * 0.01) < (fromIntegral ceilingpc - pc))
                       then floorpc
                       else ceilingpc
       rest    <- genShape (n-1) maxdepth p
       restint <- genShape (numDisj - numProps) (maxdepth-1) p
       return $ (Shp numProps restint):rest

{- genDisjunct : Given a shape,
                 the current set of parameters,
         a list of available variables and
         an atom,
   it chooses the atoms and the operators to fill the shape and turn it into a formula,
   which will not include said atom in its top level -}
genDisjunct:: Shape -> Params -> Formula -> State StdGen Formula
genDisjunct (Shp nump sh) p bannedAtom = do
        props <- genProp nump p bannedAtom
        ops <- genOps sh p
        return $ For (props++ops)

{- genProp : given the number of atoms wanted,
                   the set of parameters
           the available variables,
           and an atom which is not allowed,
it returns the required number of atoms -}
genProp :: Int -> Params -> Formula -> State StdGen [Formula]
genProp 0 _ _ = return []
genProp nump p bannedAtom =
    do
       rn  <- nextR
       res <- genProp (nump-1) p bannedAtom
       let avail = takeUsedP (replicate (pvars p) 1) (bannedAtom:res)
       let prop = choose avail rn
       f <- randNeg (Fprop prop) (pneg p)
       return (f:res)

-- takeUsedP : Removes from the bitmap of all possible proposition symbols those already used
takeUsedP :: [Int] -> [Formula] -> [Int]
takeUsedP l [] = l
takeUsedP l (Fprop n:fl) = takeUsedP ( take (n-1) l ++(0:drop n l)) fl
takeUsedP l (Fnot (Fprop n):fl) = takeUsedP ( take (n-1) l ++ (0:drop n l)) fl
takeUsedP l (_:fl) = takeUsedP l fl

-- genOps : Given a list of shapes (formula structures), returns the
-- formulas resulting from filling in the blanks in the shapes.
genOps :: [Shape] -> Params -> State StdGen [Formula]
genOps [] _ = return []
genOps (s:shapes) p = do
       -- BOX Case (the only case)
       orform <- genDisjunct s p (For [])
       rel <- nextRn 2 -- 2 because 2 modalities: {H,S} TODO Instead of Int, use data Player = H | S ?
       f <- randNeg (Fbox rel orform) (pneg p)
       res <- genOps shapes p
       return (f:res)


randNeg:: Formula -> Int -> State StdGen Formula
randNeg f n = do rn <- nextR
                 return $ if n > rn then f else Fnot f

genDisjunctList :: [Shape] -> Params -> State StdGen [Formula]
genDisjunctList [] _ = return []
genDisjunctList (s:shapes) p =
    do disj <- genDisjunct s p (For [])
       rdisj <- genDisjunctList shapes p
       return (disj:rdisj)

generateFormula ::  Params -> State StdGen String
generateFormula p =
    do shapes <- genShape (numclauses p) (gdepth p) p
       forms <- genDisjunctList shapes p
       return (simpleOutput forms)

generateFormulaList ::  Int -> Params -> State StdGen [String]
generateFormulaList 0 _ = return []
generateFormulaList n p =
  do frm <- generateFormula p
     lfrm <- generateFormulaList (n-1) p
     return (frm:lfrm)

-- writeList : Given a filename, and a list of strings,
--             writes the strings to a file with that name
writeList :: String -> Int -> [String] -> IO ()
writeList _ _ [] = return ()
writeList fname n (f:fl)
  = do writeFile (fname ++ "." ++ show n ++ ".cnf") f
       writeList fname (n-1) fl

-- nextR : Returns a fresh random number, range 1-100
nextR :: State StdGen Int
nextR = do gen <- get
           let (num, newgen) = randomR (1,100) gen
           put newgen
           return num

-- nextR : Returns a fresh random number, range 1-n
nextRn :: Int -> State StdGen Int
nextRn n = do gen <- get
              let (num, newgen) = randomR (1,n) gen
              put newgen
              return num

renderFormula :: Formula -> String
renderFormula formula = case formula of
    Fprop n   -> "P" ++ show n
    Fnot f    -> "-" ++ renderFormula f
    For fs    -> intercalate " v " (map renderFormula fs)
    Fbox r f  -> "[R" ++ show r ++ "](" ++ renderFormula f ++ ")"

simpleOutput :: [Formula] -> String
simpleOutput input = unlines $ "begin":addSemicolon (map renderFormula input) ++ ["end"]

addSemicolon :: [String] -> [String]
addSemicolon xs = map (\x -> x ++ ";") xs
