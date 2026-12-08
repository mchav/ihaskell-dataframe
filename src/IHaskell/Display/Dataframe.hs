module IHaskell.Display.Dataframe where

import           IHaskell.Display

import qualified DataFrame as D
import           DataFrame.Display.Web.Chart (Chart)
import qualified DataFrame.Display.Web.Chart as Chart
import qualified DataFrame.Display.Web.Chart.Typed as Typed
import DataFrame (DataFrame)

import           Data.Aeson.Text (encodeToLazyText)
import qualified Data.Text.Lazy as TL

instance IHaskellDisplay DataFrame where
  display val = return $ Display [stringDisplay, markdownDisplay]
    where
      str = D.toMarkdown' val
      stringDisplay = plain str
      markdownDisplay = markdown str

instance IHaskellDisplay Chart where
  display c = return $ Display [vegalite (TL.unpack (encodeToLazyText (Chart.toVegaSpec c)))]

instance IHaskellDisplay (Typed.Chart cols) where
  display c = return $ Display [vegalite (TL.unpack (encodeToLazyText (Typed.toVegaSpec c)))]
