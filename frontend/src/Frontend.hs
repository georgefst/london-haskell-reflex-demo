module Frontend where

import Common.Route
import Control.Monad
import Data.Functor
import Data.Map (Map)
import Data.Text (Text)
import Data.Text qualified as T
import GHCJS.DOM (currentWindowUnchecked)
import GHCJS.DOM.EventM (EventName, on)
import GHCJS.DOM.GlobalEventHandlers (resize)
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
        ( do
            el "title" $ text "London Haskell Demo"
            el "style"
                $ text
                -- TODO can we do this via a CSS file? plus stuff like SVG width/height?
                $ "@font-face { font-family: 'P22 Johnston Underground'; src: url("
                    <> static @"fonts/P22JohnstonUnderground-Regular.ttf"
                    <> "); }"
        )
        ( mdo
            -- TODO ideally we'd use ResizeObserver...
            -- but `jsaddle-dom` hasn't been regenerated since that came in to existence,
            -- so we'd have to go pretty low-level
            windowSize <- fmap join $
                prerender
                    (pure $ constDyn 1) -- server has no window
                    do
                        window <- currentWindowUnchecked
                        holdDomValue window resize
                            $ fmap (fmap fromIntegral)
                            $ V2
                                <$> getInnerWidth window
                                <*> getInnerHeight window
            let mousePosNormalized = zipDynWith (/) mousePos windowSize
            mousePos <-
                holdDyn 0 . fmap (fmap fromIntegral . uncurry V2) . domEvent Mousemove . fst
                    =<<
                    -- TODO simpler alternatives? potentially allowing us to drop mdo?
                    -- a `div` covering the whole page, so we see the mouse wherever it is
                    elAttr'
                        "div"
                        ("style" =: "position: fixed; inset: 0")
                        ( logo
                            -- TODO use original diagram hue (197) and size at (maxX,maxY)
                            (mousePosNormalized <&> \(V2 _ y) -> "hsl(" <> T.show (360 * y) <> ", 100%, 42%)")
                            (mousePosNormalized <&> \(V2 x _) -> T.show (16 * x))
                        )
            -- for debugging
            -- display $ traceDyn "windowSize" windowSize
            -- display $ traceDyn "mousePos" mousePos
            pure ()
        )

logo :: (DomBuilder t m, PostBuild t m) => Dynamic t Text -> Dynamic t Text -> m ()
logo legColour textSize = svgEl "svg" ("viewBox" =: "0 0 63 72" <> "style" =: "width: 100%; height: 100%") do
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
                <> "font-family" =: "P22 Johnston Underground"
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

-- | A value read from the DOM, which is re-read each time the given event fires.
holdDomValue ::
    (TriggerEvent t m, MonadJSM m, MonadHold t m, IsEventTarget target, IsEvent event) =>
    target -> EventName target event -> JSM a -> m (Dynamic t a)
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
