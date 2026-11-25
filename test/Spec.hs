module Main (main) where

import Test.Hspec

import qualified OpenSpec.Workspace.ChangeListSpec    as CL
import qualified OpenSpec.Workspace.SpecDiffSpec      as SD
import qualified OpenSpec.Workspace.StateDashboardSpec as DS

main :: IO ()
main = hspec $ do
  describe "OpenSpec.Workspace.ChangeList" CL.spec
  describe "OpenSpec.Workspace.SpecDiff" SD.spec
  describe "OpenSpec.Workspace.StateDashboard" DS.spec
