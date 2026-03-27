{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ConstraintKinds #-}

module CPU.Defs (S,Clk,Addr(..),W(..),Reg(..),PC(..),Write(..),Read(..),Jump(..),Validity(..), Predicted(..)) where

import Clash.Prelude hiding (Read)
import Text.Printf (printf)

type S a = Signal System a
type Clk = HiddenClockResetEnable System

newtype Addr = Addr {addr :: BitVector 16} deriving newtype  (Eq, Num, Enum)
                                           deriving stock    (Generic)
                                           deriving anyclass (NFDataX)
newtype PC   = PC   {pc   :: BitVector 16} deriving newtype  (Eq, Num, Enum)
                                           deriving stock    (Generic)
                                           deriving anyclass (NFDataX)
newtype W    = W    {w    :: BitVector 16} deriving newtype  (Eq, Num, Enum)
                                           deriving stock    (Generic)
                                           deriving anyclass (NFDataX)
newtype Reg  = Reg  {reg  :: BitVector 4}  deriving newtype  (Eq, Num, Enum)
                                           deriving stock    (Generic)
                                           deriving anyclass (NFDataX)

data Write a = Write a W | NoWrite deriving (Eq, Show, Generic, NFDataX)

data Read a = Read a | NoRead deriving (Eq, Show, Generic, NFDataX)

data Jump = Jump PC | NoJump deriving (Eq, Show, Generic, NFDataX)

data Validity = Invalid | Valid deriving (Eq, Show, Generic, NFDataX)

newtype Predicted a = Predicted {prediction :: a}
    deriving newtype  (Eq, Num)
    deriving stock    (Generic)
    deriving anyclass (NFDataX)

instance Show Addr where show (Addr a) = printf "[Addr %x]" (fromEnum a)
instance Show PC where show (PC a)     = printf "[PC %x]"   (fromEnum a)
instance Show W where show (W a)       = printf "[W %x]"    (fromEnum a)
instance Show Reg where show (Reg a)   = printf "[Reg %x]"  (fromEnum a)
instance Show a => Show (Predicted a) where
    show (Predicted a) = printf "[Pred %s]" (show a)
