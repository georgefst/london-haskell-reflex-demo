{-# OPTIONS_GHC -Wno-orphans #-}

module Frontend where

import Common.Route
import Control.Monad
import Data.Functor
import Data.Map (Map)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Records (HasField (getField))
import GHCJS.DOM (currentWindowUnchecked)
import GHCJS.DOM.EventM (EventName, event, on)
import GHCJS.DOM.GlobalEventHandlers (mouseMove, resize)
import GHCJS.DOM.MouseEvent (getClientX, getClientY)
import GHCJS.DOM.Types (IsEvent, IsEventTarget, JSM, MonadJSM, liftJSM)
import GHCJS.DOM.Window (getInnerHeight, getInnerWidth)
import Linear.V2
import Obelisk.Frontend
import Obelisk.Generated.Static
import Obelisk.Route
import Reflex.Dom hiding (EventName, Window)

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
                        window <- currentWindowUnchecked
                        -- TODO ideally we'd use ResizeObserver...
                        -- but `jsaddle-dom` hasn't been regenerated since that came in to existence,
                        -- so we'd have to go pretty low-level
                        windowSize <-
                            holdDomValue window resize
                                $ fmap (fmap fromIntegral)
                                $ V2
                                    <$> getInnerWidth window
                                    <*> getInnerHeight window
                        mousePos <-
                            holdDyn 0
                                =<< wrapDomEvent window (`on` mouseMove) do
                                    e <- event
                                    fmap (fmap fromIntegral) $ V2 <$> getClientX e <*> getClientY e
                        pure $ zipDynWith (/) mousePos windowSize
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

-- | A value read from the DOM, which is re-read each time the given event fires.
holdDomValue ::
    (TriggerEvent t m, MonadJSM m, MonadHold t m, IsEventTarget target, IsEvent ev) =>
    target -> EventName target ev -> JSM a -> m (Dynamic t a)
holdDomValue t e f = do
    x0 <- liftJSM f
    xs <- wrapDomEvent t (`on` e) $ liftJSM f
    holdDyn x0 xs

-- kinda slop... "SVG elements must be created in the SVG namespace, or the browser treats them as unknown HTML tags"
-- TODO ideally we'd maybe use https://hackage.haskell.org/package/reflex-dom-svg
-- but that's probably bitrotted enough to warrant a full rewrite
-- we should also look in to reviving https://hackage.haskell.org/package/diagrams-reflex
svgEl :: (DomBuilder t m, PostBuild t m) => Text -> Map Text Text -> m a -> m a
svgEl name = svgElDyn name . constDyn
svgElDyn :: (DomBuilder t m, PostBuild t m) => Text -> Dynamic t (Map Text Text) -> m a -> m a
svgElDyn = elDynAttrNS $ Just "http://www.w3.org/2000/svg"

instance HasField "x" (V2 a) a where
    getField (V2 x _) = x
instance HasField "y" (V2 a) a where
    getField (V2 _ y) = y
