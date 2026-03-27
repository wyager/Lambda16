{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
module CPU.Fetch.MicroFetch (microfetch, test) where

import Clash.Prelude hiding (empty)
import CPU.Defs (S, Clk, W, PC, Jump(..), Write(..), Reg, Predicted(..))
import CPU.Rewrite.Microcode (microcode)
import CPU.Fetch.Fetch (fetch)
import CPU.Ops (Op(..), package, Fetched(..), invalidated)
-- Testing
import CPU.Simulation.RAM (ram)
import CPU.Cache.WriteCache as WC (WriteCache, empty)
import CPU.Rewrite.RewriteBlocks (microfetchRewrite)
import CPU.Fetch.SimplePredictor as PR (PCHash, Predictor, empty)
import qualified Prelude as P
import CPU.Safety.Stages (Stage(F,X))

microfetch :: (Clk, KnownNat n) => S (Fetched X) -> S (WriteCache n Reg) -> S W -> S Bool -> S Jump -> S (PC, (Fetched F))
microfetch x_op cache mem stall jmp = bundle (mem_read_addr, f_op)
    where
    (mem_read_addr, read_data) = unbundle $ fetch x_op mem micro_stall jmp
    -- Removes Ldrs for which we already know r[a] and r[b] so they don't get microcoded
    rewritten = microfetchRewrite <$> cache <*> (package <$> read_data)
    (micro_stall, f_op) = unbundle $ microcode stall rewritten jumping
    jumping = (\x -> if x == NoJump then False else True) <$> jmp

empty' :: S (WriteCache 0 Reg)
empty' = pure WC.empty

empty'' :: S (Fetched X) -- (Predictor 0 0)
empty'' = pure invalidated --PR.empty

-- Helper to run a Clk-constrained circuit under simulation generators.
-- Each testN below builds a circuit with a feedback loop (pc drives ram,
-- ram drives microfetch, microfetch produces pc), all of which needs
-- HiddenClockResetEnable. Wrapping the whole thing in withClockResetEnable
-- gives sampleN something concrete to observe.
sim :: NFDataX a => (Clk => S a) -> Int -> [a]
sim circuit n = sampleN n (withClockResetEnable systemClockGen systemResetGen enableGen circuit)

-- The testN circuits wire ram → microfetch in a feedback loop, which
-- requires HiddenClockResetEnable. We build each circuit as a value of
-- type (Clk => S Op) — extracting opOf inside the Signal so we can
-- sample raw Ops directly — and run it via `sim`.
testCircuit :: Clk => Vec 65536 W -> S Bool -> S Jump -> S Op
testCircuit ram_contents stall jump = opOf <$> ops
  where
    mem = ram ram_contents
    (instrs, _) = unbundle $ mem pc 0 (pure NoWrite)
    (pc, ops)   = unbundle $ microfetch empty'' empty' instrs stall jump

test :: Either String ()
test = test1 >> test2 >> test3 >> test4 >> test5 >> test6 >> test7 >> test8

check :: String -> [Op] -> [Op] -> Either String ()
check name expected actual
  | actual == expected = Right ()
  | otherwise = Left $ P.concat
      [name, " failure.\nexpected: ", show expected, "\nactual: ", show actual]

test1 :: Either String ()
test1 = check "Microfetch test 1" [Nop, Nop, Mov 0 0, Mov 0 0] $
  sim (testCircuit (repeat 0) (pure False) (pure NoJump)) 4

test2 :: Either String ()
test2 = check "Microfetch test 2" [Nop, Nop, Add 2 3 4, Jmp 0x345] $
  sim (testCircuit ((0x1234 :> 0x2345 :> Nil) ++ repeat 0) (pure False) (pure NoJump)) 4

test3 :: Either String ()
test3 = check "Microfetch test 3" [Nop, Nop, Add 2 3 4, Add 2 3 4, Add 2 3 4, Jmp 0x345] $
  sim (testCircuit ((0x1234 :> 0x2345 :> Nil) ++ repeat 0)
                   (fromList [False, False, True, True, False, False])
                   (pure NoJump)) 6

test4 :: Either String ()
test4 = check "Microfetch test 4" [Nop, Nop, Add 2 3 4, Add 2 3 4, Jmp 0x345] $
  sim (testCircuit ((0x1234 :> 0x2345 :> Nil) ++ repeat 0)
                   (fromList [False, False, True, False, False])
                   (pure NoJump)) 5

test5 :: Either String ()
test5 = check "Microfetch test 5" [Nop, Nop, Add 2 3 4, Jmp 0x000, Nop, Add 2 3 4] $
  sim (testCircuit ((0x1234 :> 0x2000 :> Nil) ++ repeat 0)
                   (pure False)
                   (fromList [NoJump, NoJump, NoJump, Jump 0x000, NoJump, NoJump])) 6

test6 :: Either String ()
test6 = check "Microfetch test 6" [Nop, Nop, Add 2 3 4, Ldr1 1 2, Nop, Ldr2 3, Add 7 8 9] $
  sim (testCircuit ((0x1234 :> 0x5123 :> 0x1789 :> Nil) ++ repeat 0)
                   (pure False)
                   (pure NoJump)) 7

test7 :: Either String ()
test7 = check "Microfetch test 7"
  [Nop, Nop, Add 2 3 4, Ldr1 1 2, Ldr1 1 2, Nop, Ldr2 3, Ldr2 3, Add 7 8 9] $
  sim (testCircuit ((0x1234 :> 0x5123 :> 0x1789 :> Nil) ++ repeat 0)
                   (fromList [False, False, False, True, False, False, True, False, False])
                   (pure NoJump)) 9

-- NB: There should never be a stall during a jump, because the jump block comes first.
test8 :: Either String ()
test8 = check "Microfetch test 8"
  [Nop, Nop, Add 2 3 4, Ldr1 1 2, Ldr1 1 2, Nop, Add 2 3 4] $
  sim (testCircuit ((0x1234 :> 0x5123 :> 0x1789 :> Nil) ++ repeat 0)
                   (fromList [False, False, False, True, False, False, False])
                   (fromList [NoJump, NoJump, NoJump, NoJump, Jump 0x0, NoJump, NoJump])) 7
