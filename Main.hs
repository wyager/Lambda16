{-# LANGUAGE FlexibleContexts #-}
import qualified CPU.Fetch.MicroFetch as MF
import Clash.Prelude
import CPU.CPU (cpu)
import CPU.Simulation.Testbed (simulateCPU, loadHexFile, toVector)
import CPU.Defs (W, Validity(Valid))
import CPU.Ops(parse)
import qualified Prelude as P

main :: IO ()
main = do
    mem <- loadHexFile "mem.hex"
    let ramContents = toVector mem :: Vec 65536 W
    putStrLn "\n-----Loaded RAM-----"
    putStrLn "------Program:------\n"
    mapM_ (\(num,op) -> putStrLn $ show num P.++ ": " P.++ show op)
          $ P.zip [(0::Int)..] $ P.map parse mem
    putStrLn "\n\n------Output:-------"
    -- simulateCPU needs HiddenClockResetEnable; provide simulation generators.
    mapM_ putStrLn $ sampleN 10000 $
        withClockResetEnable systemClockGen systemResetGen enableGen $
        simulateCPU ramContents
    