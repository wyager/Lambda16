{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE FlexibleContexts #-}
module Adapter (topEntity) where

import CPU.CPU(cpu)
import Clash.Prelude
import CPU.Defs(S, Clk, Addr(..), W(..), Reg(..), Read(..), Write(..), PC(..))

type Bv = BitVector 16
type Rv = BitVector 4

a $>> f = f <$> a

-- Core adapter logic: unwrap ADTs from cpu into bare wire types.
-- Factored out so the where-clause bindings that call `cpu` (which
-- needs HiddenClockResetEnable) are inside the Clk scope.
adapter :: Clk => S (Bv, Bv) -> S (Bv, Bv) -> S (Bv, Bv, Rv, Rv, (Bool, Bv, Bv), (Bool, Rv, Bv), Bool)
adapter mem regs = bundle (mr1, mr2, rr1, rr2, memwrite, regwrite, halt)
    where
    dup f (a,b) = (f a, f b)
    (rpc, raddr, rregs, wmem, wregs, halt, _) = unbundle $ cpu (dup W <$> mem) (dup W <$> regs)
    mr1 = rpc $>> \(PC pc) -> pc
    mr2 = raddr $>> \case
        Read (Addr a) -> a
        NoRead -> 0
    (rr1, rr2) = unbundle $ rregs $>> \case
        Read (Reg r1, Reg r2) -> (r1, r2)
        NoRead                -> (0,0)
    memwrite = wmem $>> \case
        Write (Addr a) (W w) -> (True, a, w)
        NoWrite              -> (False, 0, 0)
    regwrite = wregs $>> \case
        Write (Reg r) (W w) -> (True, r, w)
        NoWrite             -> (False, 0, 0)

-- Modern Clash requires explicit clock/reset ports on topEntity.
-- enableGen is const-True so no enable port is emitted.
topEntity
  :: Clock System
  -> Reset System
  -> S (Bv, Bv)
  -> S (Bv, Bv)
  -> S (Bv, Bv, Rv, Rv, (Bool, Bv, Bv), (Bool, Rv, Bv), Bool)
topEntity clk rst mem regs =
    withClockResetEnable clk rst enableGen (adapter mem regs)
{-# ANN topEntity
  (Synthesize
    { t_name   = "lambda16"
    , t_inputs = [ PortName "clk", PortName "rst"
                 , PortName "mem", PortName "regs" ]
    , t_output = PortName "out"
    }) #-}
{-# NOINLINE topEntity #-}
