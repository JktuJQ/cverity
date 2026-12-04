module Cverity.Syntax.Parse.Error
    ( Error
    ) where

import Text.Megaparsec (ShowErrorComponent (..))

data Error
    deriving (Eq, Ord, Show)

instance ShowErrorComponent Error where
    showErrorComponent err = case err of {}
