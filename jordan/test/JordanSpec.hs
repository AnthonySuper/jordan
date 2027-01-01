module Main
  ( main,
  )
where

import qualified Jordan.DiscriminatedSpec as DS
import qualified Jordan.FromJSON.AttoparsecSpec as APS
import qualified Jordan.FromJSON.Class.InternalSpec as CIS
import qualified Jordan.FromJSON.FastSpec as FS
import qualified Jordan.FromJSON.UnboxedReportingSpec as UR
import qualified Jordan.GenericOptionsSpec as GOS
import qualified Jordan.JSONKeySpec as JKS
import qualified Jordan.RoundTripSpec as RTS
import qualified Jordan.SchemaSpec as SS
import qualified Jordan.StandardInstancesSpec as SIS
import qualified Jordan.ToJSON.BuilderSpec as BS
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  APS.spec
  FS.spec
  BS.spec
  RTS.spec
  UR.spec
  JKS.spec
  DS.spec
  GOS.spec
  SIS.spec
  CIS.spec
  SS.spec
