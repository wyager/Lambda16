{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Unit tests for the Lambda16 4-stage pipelined CPU.
--
-- Tests the instruction decoder and hazard-detection primitives
-- (RAW register and memory conflicts).
--
-- Run with:  ghc Tests.hs -e main
module Main (main, tests) where

import Clash.Prelude
import qualified Prelude as P

import CPU.Defs (W(..), Reg(..), Addr(..), PC(..))
import CPU.Ops (Op(..), parse)
import CPU.Hazard.Hazard (regConflict, memConflict,
                          opRegReads, opRegWrites,
                          opMemReads, opMemWrites, hazard)

-- Test harness ---------------------------------------------------------------

data Result = Pass | Fail String deriving (Eq)

expect :: (Eq a, Show a) => String -> a -> a -> (String, Result)
expect name actual expected
    | actual == expected = (name, Pass)
    | otherwise = (name, Fail msg)
  where
    msg = "expected " P.++ show expected P.++ " but got " P.++ show actual

expectTrue :: String -> Bool -> (String, Result)
expectTrue name b = expect name b True

expectFalse :: String -> Bool -> (String, Result)
expectFalse name b = expect name b False

tests :: [(String, Result)]
tests = decoderTests P.++ hazardPrimTests P.++ rawTests

report :: [(String, Result)] -> IO ()
report results = do
    P.mapM_ printLine results
    let failures = [msg | (_, Fail msg) <- results]
    P.putStrLn ""
    P.putStrLn $ show (P.length results - P.length failures)
              P.++ "/" P.++ show (P.length results) P.++ " passed"
    if P.null failures
       then P.putStrLn "ALL TESTS PASSED"
       else P.error "TESTS FAILED"
  where
    printLine (name, Pass)    = P.putStrLn $ "PASS  " P.++ name
    printLine (name, Fail m)  = P.putStrLn $ "FAIL  " P.++ name P.++ ": " P.++ m

main :: IO ()
main = report tests

-- Decoder tests --------------------------------------------------------------
-- Encoding: [15:12]=opcode, [11:8]=rA/imm-hi, [7:4]=rB/imm-lo, [3:0]=rT
-- Opcodes: 0=Mov 1=Add 2=Jmp 3=Halt 4=Ld 5=Ldr 6=Jeq 7=St

decoderTests :: [(String, Result)]
decoderTests =
    [ expect "decode Mov"  (parse (W 0x0ABC)) (Mov (W 0xAB) (Reg 0xC))
    , expect "decode Add"  (parse (W 0x1123)) (Add (Reg 1) (Reg 2) (Reg 3))
    , expect "decode Jmp"  (parse (W 0x2ABC)) (Jmp (PC 0xABC))
    , expect "decode Halt" (parse (W 0x3000)) Halt
    , expect "decode Ld"   (parse (W 0x4ABC)) (Ld (Addr 0xAB) (Reg 0xC))
    , expect "decode Ldr"  (parse (W 0x5456)) (Ldr (Reg 4) (Reg 5) (Reg 6))
    , expect "decode Jeq"  (parse (W 0x6125)) (Jeq (Reg 1) (Reg 2) (PC 5))
    , expect "decode St"   (parse (W 0x7A34)) (St (Reg 0xA) (Addr 0x34))
    , expect "decode unknown -> Nop" (parse (W 0xF000)) Nop
    ]

-- Hazard primitive tests -----------------------------------------------------

hazardPrimTests :: [(String, Result)]
hazardPrimTests =
    [ -- regConflict: reads (a,b), write w → conflict if a==w or b==w
      expectTrue  "regConflict left match"   (regConflict (Reg 1, Reg 2) (Reg 1))
    , expectTrue  "regConflict right match"  (regConflict (Reg 1, Reg 2) (Reg 2))
    , expectFalse "regConflict no match"     (regConflict (Reg 1, Reg 2) (Reg 3))
    , -- memConflict: straightforward address equality
      expectTrue  "memConflict equal"        (memConflict (Addr 42) (Addr 42))
    , expectFalse "memConflict unequal"      (memConflict (Addr 42) (Addr 43))
    , -- opRegReads
      expect "opRegReads Add"   (opRegReads  (Add (Reg 1) (Reg 2) (Reg 3)))
                                (Just (Reg 1, Reg 2))
    , expect "opRegReads Ldr1"  (opRegReads  (Ldr1 (Reg 4) (Reg 5)))
                                (Just (Reg 4, Reg 5))
    , expect "opRegReads Mov"   (opRegReads  (Mov (W 1) (Reg 1))) Nothing
    , -- opRegWrites
      expect "opRegWrites Mov"  (opRegWrites (Mov (W 1) (Reg 5))) (Just (Reg 5))
    , expect "opRegWrites Ld"   (opRegWrites (Ld (Addr 1) (Reg 6))) (Just (Reg 6))
    , expect "opRegWrites Halt" (opRegWrites Halt) Nothing
    ]

-- RAW (read-after-write) hazard detection ------------------------------------
-- hazard reads writes conflict decode wait writeback
--   = True iff decode reads something that wait OR writeback writes

regHazard :: Op -> Op -> Op -> Bool
regHazard = hazard opRegReads opRegWrites regConflict

memHazard :: Op -> Op -> Op -> Bool
memHazard = hazard opMemReads opMemWrites memConflict

rawTests :: [(String, Result)]
rawTests =
    [ -- Add reads r1,r2; wait stage writes r1 → RAW
      expectTrue "RAW: Add after Mov same reg (wait)"
        (regHazard (Add (Reg 1) (Reg 2) (Reg 3))
                   (Mov (W 0) (Reg 1))
                   Nop)
    , -- Add reads r1,r2; writeback stage writes r2 → RAW
      expectTrue "RAW: Add after Ld same reg (writeback)"
        (regHazard (Add (Reg 1) (Reg 2) (Reg 3))
                   Nop
                   (Ld (Addr 0) (Reg 2)))
    , -- Add reads r1,r2; nothing in flight writes r1 or r2
      expectFalse "no RAW: independent regs"
        (regHazard (Add (Reg 1) (Reg 2) (Reg 3))
                   (Mov (W 0) (Reg 5))
                   (Mov (W 0) (Reg 6)))
    , -- Jeq reads r1,r2; wait writes r1
      expectTrue "RAW: Jeq after Add"
        (regHazard (Jeq (Reg 1) (Reg 2) (PC 10))
                   (Add (Reg 4) (Reg 5) (Reg 1))
                   Nop)
    , -- Decode stage doesn't read → no hazard regardless
      expectFalse "no RAW: Halt reads nothing"
        (regHazard Halt (Mov (W 0) (Reg 1)) (Mov (W 0) (Reg 2)))
    , -- Memory RAW: Ld addr 42, St writes addr 42 → conflict
      expectTrue "mem RAW: Ld after St same addr"
        (memHazard (Ld (Addr 42) (Reg 1))
                   (St (Reg 2) (Addr 42))
                   Nop)
    , expectFalse "no mem RAW: different addr"
        (memHazard (Ld (Addr 42) (Reg 1))
                   (St (Reg 2) (Addr 43))
                   Nop)
    ]
