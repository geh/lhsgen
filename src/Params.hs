{-# OPTIONS_GHC -fno-warn-missing-fields #-}
module Params

where 

import System.Console.CmdArgs

defaultParams :: Annotate Ann
defaultParams = record Params{}
             [ numinst       := 1 += name "#" += help "Number of Instances to Generate"
             , numclauses    := 5 += name "c" += name "num-clauses" += help "Number of Clauses to Generate per Instance"
             , csize         := "[0,0,1]" += name "clause-size"
                                          += help "Clause-size distribution (list of relative weights: position 1 = size 1, position 2 = size 2, etc.). Default: [0,0,1] (always size 3)."
             , gdepth        := 6  += name "global-depth" += help "Global (maximum) depth"
             , pvars         := 5  += name "prop-vars"   += help "Number of prop vars"
             , pneg          := 50 += name "proba-neg"   += help "Probability of a negation"
             , pop           := 50 += name "proba-op"    += help "Probability of an operator"
             , pnom          := 0  += name "proba-nabla"
                                   += help "Probability of generating Nabla (N1). 0 disables it."
             , fol           := False += name "fol" += name "f"
                                      += help "Also generate FOL translations in TPTP format"
             , hidesummary   := False += name "H" += name "hide-summary" += help "Hide summary of parameters used"
             ]


data Params = Params{
       numinst       ::Int, -- Number of Instances to Generate.
       numclauses    ::Int, -- Number of Clauses to Generate per Instance.
       csize         ::String, -- Size of a Clause. (ie [1,1,1] means same chance for length 1,2 or 3)
       gdepth        ::Int, -- Global (maximum) Depth
       pvars         ::Int, -- Number of prop vars.
       pneg          ::Int, -- Probability of a negation
       pop           ::Int,  -- Probability of an operator
       pnom          ::Int,  -- Probability of a nabla
       fol           ::Bool, -- Also generate FOL translation
       hidesummary   ::Bool  -- Wether to hide or not the summary of parameters used
   } deriving (Show, Data, Typeable)

