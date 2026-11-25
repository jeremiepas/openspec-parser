-- | The public interface for the openspec-parser library.
--
-- The library exposes the core parsing functions that can be used to examine an
-- OpenSpec workspace.
--
-- The exported modules are
--   * `OpenSpec.Workspace.ChangeList` – reading change directories and
--     counting tasks.
--   * `OpenSpec.Workspace.SpecDiff` – parsing OpenSpec specifications and
--     computing diffs.
--
-- The sub‑modules implement all the functionality originally found in the
-- open‑source applications.  No identifiers from those applications remain in
-- the public API – only the minimal, well‑typed surface that a user of this
-- library needs.
module OpenSpec.Workspace
  ( -- * Change list
    module OpenSpec.Workspace.ChangeList
    -- * Spec diff
  , module OpenSpec.Workspace.SpecDiff
  ) where

import OpenSpec.Workspace.ChangeList
import OpenSpec.Workspace.SpecDiff
