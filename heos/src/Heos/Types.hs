-- |
-- Module      : Heos.Types
-- Description : Every type of the protocol in one import
-- Copyright   : (c) 2026 Cybervoid
-- License     : MIT
-- Maintainer  : cybervoid@shenshin.nl
-- Stability   : experimental
--
-- The types live by subject, one module per command group of the
-- specification: "Heos.Types.System", "Heos.Types.Player" and
-- "Heos.Types.Browse". This module re-exports them all.
module Heos.Types (
  module Heos.Types.System,
  module Heos.Types.Player,
  module Heos.Types.Browse,
) where

import Heos.Types.Browse
import Heos.Types.Player
import Heos.Types.System
