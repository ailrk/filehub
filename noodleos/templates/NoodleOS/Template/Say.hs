{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE RankNTypes #-}
-- | The text of the pages the server draws, in the reader's language.
--
-- Text is written in English where it's shown, and `tr` gives it in the
-- language of whoever the page is for (NoodleOS.Locale.say looks it up by
-- what it says). Which language that is comes with the page, not with each
-- piece of it: a function that shows text says so in its type (`Saying =>`),
-- and whoever draws the page says the language once (`saying`).
module NoodleOS.Template.Say
  ( Saying
  , saying
  , tr
  , say_
  , filled
  ) where

import NoodleOS.Prelude
import Lucid (Html, toHtml)
import NoodleOS.Locale (Locale)
import NoodleOS.Locale qualified as Locale


-- | This shows text: it's drawn in some language.
type Saying = (?language :: Locale)


-- | Draw something in a language.
saying :: Locale -> (Saying => a) -> a
saying language drawn = let ?language = language in drawn


-- | A piece of text, in the page's language: for an attribute, or to build on.
tr :: Saying => Text -> Text
tr = Locale.say ?language


-- | A piece of text, in the page's language, as what an element holds.
say_ :: Saying => Text -> Html ()
say_ = toHtml . tr


-- | A piece of text with something to fill in, where its braces say:
-- filled "Expires {when}" [("when", t)].
filled :: Saying => Text -> [(Text, Text)] -> Text
filled english = foldl' (\said (name, value) -> txt_replace ("{" <> name <> "}") value said) (tr english)
