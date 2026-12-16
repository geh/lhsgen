module Main (main)

where

import System.Random(StdGen,randomR,newStdGen)
import Control.Monad.State(get,put,State,evalState)
import Control.Monad(unless,replicateM, when)
import System.Console.CmdArgs ( summary, (+=), cmdArgs_ )
import Data.List (intercalate)

import Params

data Formula
    = Fprop Player Int
    | Fnot  Formula
    | For  [Formula]
    | Fbox Player Formula
    | Nabla
   deriving Show

data Player = L | R deriving (Eq, Show)

data Shape = Shp Int [Shape] deriving Show

data FOLFormula
    = Pred String String
    | Equal String String
    | FNot FOLFormula
    | FOr FOLFormula FOLFormula
    | FImplies FOLFormula FOLFormula
    | FForall String FOLFormula
    deriving Show

main :: IO ()
main = do params <- cmdArgs_ $ defaultParams += summary header
          runWithParams params

runWithParams :: Params -> IO ()
runWithParams params =
   do unless (hidesummary params) $ putStrLn $ "Setting the following parameters:\n" ++ show params
      frmList <- evalState (generateFormulaList (numinst params) params) `fmap` newStdGen
      let name = getName params
      writeList name (numinst params) frmList
      when (fol params) $ writeTPTPList name (numinst params) frmList

getName :: Params -> String
getName params
 = "lhscnf" ++
    "C"  ++ show (numclauses params) ++ "-" ++
    "S"  ++ (csize params)           ++ "-" ++
    "GD" ++ show (gdepth params)     ++ "-" ++
    "NP" ++ show (pvars params)      ++ "-" ++
    "PN" ++ show (pnom params)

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
genShape n 0 p = do
      r <- randomInt (1,100)
      let numDisj = choose (read $ csize p) r
      rest <- genShape (n-1) 0 p
      return $ (Shp numDisj []):rest
genShape n maxdepth p = do
    r <- randomInt (1,100)
    r2 <- randomInt (1,100)
    let numDisj = choose (read $ csize p) r
        pc = fromIntegral (pop p * numDisj) * 0.01
        numProps = roundRandomly pc r2
    rest <- genShape (n-1) maxdepth p
    restint <- genShape (numDisj - numProps) (maxdepth-1) p
    return $ Shp numProps restint : rest

roundRandomly :: Double -> Int -> Int
roundRandomly x r =
    let lo = floor x
        hi = ceiling x
    in if lo == hi || fromIntegral r * 0.01 < fromIntegral hi - x
       then lo
       else hi

{- genDisjunct : Given a shape,
                 the current set of parameters,
         a list of available variables and
         an atom,
   it chooses the atoms and the operators to fill the shape and turn it into a formula,
   which will not include said atom in its top level -}
genDisjunct:: Params -> Formula -> Shape -> State StdGen Formula
genDisjunct p bannedAtom (Shp nump sh) = do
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
genProp nump p bannedAtom = do
    rn <- randomInt (1,100)
    res <- genProp (nump-1) p bannedAtom
    if rn <= pnom p && not (any hasNabla (bannedAtom:res))
        then do
            f <- randNeg Nabla (pneg p)
            return (f:res)
        else do
            rnProp <- randomInt (1,100)
            rp <- randomPlayer
            let avail = takeUsedP rp (replicate (pvars p) 1) (bannedAtom:res)
                prop = choose avail rnProp
            f <- randNeg (Fprop rp prop) (pneg p)
            return (f:res)

hasNabla :: Formula -> Bool
hasNabla Nabla    = True
hasNabla (Fnot f) = hasNabla f
hasNabla (For fs) = any hasNabla fs
hasNabla _        = False

-- takeUsedP : Removes from the bitmap of all possible proposition symbols those already used
takeUsedP :: Player -> [Int] -> [Formula] -> [Int]
takeUsedP _ l [] = l
takeUsedP player l (Fprop pl n:fl)
    | player == pl = takeUsedP player (remove n l) fl
    | otherwise    = takeUsedP player l fl
takeUsedP player l (Fnot (Fprop pl n):fl)
    | player == pl = takeUsedP player (remove n l) fl
    | otherwise    = takeUsedP player l fl
takeUsedP player l (_:fl) = takeUsedP player l fl

remove :: Int -> [Int] -> [Int]
remove n l = take (n-1) l ++ (0 : drop n l)


-- genOps : Given a list of shapes (formula structures), returns the
-- formulas resulting from filling in the blanks in the shapes.
genOps :: [Shape] -> Params -> State StdGen [Formula]
genOps shapes p = mapM genOp shapes
  where genOp s = do
          orform <- genDisjunct p (For []) s
          rel <- randomPlayer
          randNeg (Fbox rel orform) (pneg p)

randNeg:: Formula -> Int -> State StdGen Formula
randNeg f n = do rn <- randomInt (1,100)
                 return $ if n > rn then f else Fnot f

randomInt :: (Int, Int) -> State StdGen Int
randomInt range = do
    gen <- get
    let (num, newgen) = randomR range gen
    put newgen
    return num

randomPlayer :: State StdGen Player
randomPlayer = do
    gen <- get
    let (num, newgen) = randomR (1::Int,2) gen
    put newgen
    return $ if num == 1 then L else R

genDisjunctList :: [Shape] -> Params -> State StdGen [Formula]
genDisjunctList shapes p = mapM (genDisjunct p (For [])) shapes

generateFormula :: Params -> State StdGen [Formula]
generateFormula p = do
    shapes <- genShape (numclauses p) (gdepth p) p
    genDisjunctList shapes p

generateFormulaList :: Int -> Params -> State StdGen [[Formula]]
generateFormulaList n p = replicateM n (generateFormula p)

-- writeList : Given a filename, and a list of strings,
--             writes the strings to a file with that name
writeList :: String -> Int -> [[Formula]] -> IO ()
writeList _ _ [] = return ()
writeList fname n (f:fl)
  = do writeFile (fname ++ "." ++ show n ++ ".cnf") (simpleOutput f)
       writeList fname (n-1) fl

writeTPTPList :: String -> Int -> [[Formula]] -> IO ()
writeTPTPList = undefined -- TODO

renderFormula :: Formula -> String
renderFormula formula = case formula of
    Fprop pl n -> "P" ++ show pl ++ show n
    Fnot f    -> "-" ++ renderFormula f
    For fs    -> intercalate " v " (map renderFormula fs)
    Fbox r f  -> "[" ++ show r ++ "](" ++ renderFormula f ++ ")"
    Nabla ->  "N1"

simpleOutput :: [Formula] -> String
simpleOutput fs = unlines $ ["begin"] ++ map ((++ ";") . renderFormula) fs ++ ["end"]
