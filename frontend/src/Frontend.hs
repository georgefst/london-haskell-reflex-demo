{-# OPTIONS_GHC -Wno-orphans #-}

module Frontend where

import Common.Route
import Control.Monad
import Data.Functor
import Data.Map (Map)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Records (HasField (getField))
import JSDOM (currentWindowUnchecked)
import JSDOM.EventM (event, on)
import JSDOM.GlobalEventHandlers (mouseMove, resize)
import JSDOM.MouseEvent (getClientX, getClientY)
import JSDOM.Types (MonadDOM, liftJSM)
import JSDOM.Window (getInnerHeight, getInnerWidth)
import Linear.V2
import Obelisk.Frontend
import Obelisk.Generated.Static
import Obelisk.Route
import Reflex.Dom

frontend :: Frontend (R FrontendRoute)
frontend =
    Frontend
        { _frontend_head = do
            el "title" $ text "London Haskell Demo"
            elAttr "link" ("rel" =: "stylesheet" <> "href" =: static @"css/style.css") blank
        , _frontend_body = do
            mousePosNormalized <- fmap join $
                prerender
                    (pure $ constDyn 0) -- server has no window
                    do
                        size <- fromIntegral <<<$>>> windowSize
                        pos <- fromIntegral <<<$>>> mousePos
                        pure $ (/) <$> pos <*> size
            logo
                (mousePosNormalized <&> \v -> "hsl(" <> T.show (197 + 360 * v.y) <> ", 100%, 42%)")
                (mousePosNormalized <&> \v -> T.show (8 * v.x))
        }

logo :: (DomBuilder t m, PostBuild t m) => Dynamic t Text -> Dynamic t Text -> m ()
logo legColour textSize = svgEl "svg" ("viewBox" =: "0 0 63 72") do
    svgEl "g" ("fill" =: "none" <> "stroke-width" =: "2") do
        line "hsl(50, 100%, 50%)" "M 40.5 32 h 12"
        line "hsl(141, 100%, 24%)" "M 40.5 34 h 12"
        line "hsl(50, 100%, 50%)" "M 28.5 22 h 24"
        line "hsl(345, 76%, 81%)" "M 28.5 20 h 24"
        line "hsl(3, 82%, 49%)" "M 34.5 27 l -10 10 c 0 0 -2 2 -2 4 v 4"
        line "hsl(32, 95%, 36%)" "M 34.5 27 l 10 10 c 0 0 2 2 2 4 v 4"
        line "hsl(32, 95%, 36%)" "M 34.5 27 l -10 -10 c 0 0 -2 -2 -2 -4 v -4"
        svgElDyn
            "path"
            ( legColour <&> \colour ->
                "stroke" =: colour
                    <> "d" =: "M 22.5 27 l -10 10 c 0 0 -2 2 -2 4 v 4"
            )
            blank
        line "hsl(197, 100%, 42%)" "M 22.5 27 l -10 -10 c 0 0 -2 -2 -2 -4 v -4"
    station 40.5 33
    station 34.5 27
    svgEl "path" ("d" =: "M 22.5 27 l 6 -6" <> "stroke" =: "black" <> "stroke-width" =: "3") blank
    station 28.5 21
    station 22.5 27
    svgEl "path" ("d" =: "M 22.5 27 l 6 -6" <> "stroke" =: "white" <> "stroke-width" =: "1") blank
    svgElDyn
        "text"
        ( textSize <&> \size ->
            "x" =: "31.5"
                <> "y" =: "57"
                <> "font-size" =: size
                <> "text-anchor" =: "middle"
                <> "dominant-baseline" =: "middle"
                <> "fill" =: "hsl(216, 100%, 27%)"
        )
        (text "London Haskell")
  where
    line colour d = svgEl "path" ("stroke" =: colour <> "d" =: d) blank
    station x y = do
        circle "black" 3
        circle "white" 2
      where
        circle colour r =
            svgEl "circle" ("fill" =: colour <> "r" =: T.show r <> "cx" =: T.show x <> "cy" =: T.show y) blank

{- Utils (to make main code simpler for demo) -}

-- TODO kinda slop...
-- "SVG elements must be created in the SVG namespace, or the browser treats them as unknown HTML tags"
-- see https://docs.reflex-frp.org/en/latest/reflex_dom_docs.html#svg
-- but that's probably bitrotted enough to warrant a full rewrite
-- we should also look in to reviving https://hackage.haskell.org/package/diagrams-reflex
-- otherwise maybe avoid defining `svgEl` in terms of `svgElDyn`, as an optimisation
svgEl :: (DomBuilder t m, PostBuild t m) => Text -> Map Text Text -> m a -> m a
svgEl name = svgElDyn name . constDyn
svgElDyn :: (DomBuilder t m, PostBuild t m) => Text -> Dynamic t (Map Text Text) -> m a -> m a
svgElDyn = elDynAttrNS $ Just "http://www.w3.org/2000/svg"

-- TODO ideally we'd use ResizeObserver...
-- but `jsaddle-dom` hasn't been regenerated since that came in to existence,
-- so we'd have to go pretty low-level
windowSize :: (MonadDOM m, MonadHold t m, TriggerEvent t m) => m (Dynamic t (V2 Int))
windowSize = do
    window <- currentWindowUnchecked
    let getWindowSize = V2 <$> getInnerWidth window <*> getInnerHeight window
    x0 <- liftJSM getWindowSize
    xs <- wrapDomEvent window (`on` resize) $ liftJSM getWindowSize
    holdDyn x0 xs
mousePos :: (MonadDOM m, MonadHold t m, TriggerEvent t m) => m (Dynamic t (V2 Int))
mousePos = do
    window <- currentWindowUnchecked
    holdDyn 0
        =<< wrapDomEvent window (`on` mouseMove) do
            e <- event
            x <- getClientX e
            y <- getClientY e
            pure $ V2 x y

instance HasField "x" (V2 a) a where
    getField (V2 x _) = x
instance HasField "y" (V2 a) a where
    getField (V2 _ y) = y

(<<$>>) :: (Functor f1, Functor f2) => (a -> b) -> f1 (f2 a) -> f1 (f2 b)
(<<$>>) = fmap . fmap
(<<<$>>>) :: (Functor f1, Functor f2, Functor f3) => (a -> b) -> f1 (f2 (f3 a)) -> f1 (f2 (f3 b))
(<<<$>>>) = fmap . fmap . fmap
