{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
module Obelisk.Generated.Static where

import qualified GHC.Types
import Data.Text (Text)
import qualified Data.Text.Internal
import Data.Monoid ((<>))

static :: forall a. StaticFile a => Text
static = "static/" <> staticPath @a

class StaticFile (s :: GHC.Types.Symbol)
    where {staticPath :: Data.Text.Internal.Text}
instance StaticFile "css/.keep"
    where {staticPath = "css/0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73-.keep"}
instance StaticFile "css/style.css"
    where {staticPath = "css/15b2iqsz1akm8c70l81rsmmcr8hd54ddb4b5aaq40l9q7gsaxwc3-style.css"}
instance StaticFile "fonts/P22JohnstonUnderground-Regular.ttf"
    where {staticPath = "fonts/1l0gzq793hlfk24y865q3xd5064gpfl3p4a1ljwfc4j1arqhrhfp-P22JohnstonUnderground-Regular.ttf"}
instance StaticFile "html/.keep"
    where {staticPath = "html/0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73-.keep"}
instance StaticFile "icons/.keep"
    where {staticPath = "icons/0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73-.keep"}
instance StaticFile "images/.keep"
    where {staticPath = "images/0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73-.keep"}
instance StaticFile "js/.keep"
    where {staticPath = "js/0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c73-.keep"}
