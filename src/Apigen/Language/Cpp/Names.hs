{-# LANGUAGE OverloadedStrings #-}
-- | C++ naming conversions for C API symbols.
module Apigen.Language.Cpp.Names
    ( pascal
    , words'
    , unwords'
    , enumTypeName
    , enumeratorName
    , idTypeName
    , unitTypeName
    , arrayTypeName
    , functionWords
    ) where

import           Apigen.Namespace (errorStem, shortNamespace, splitNamespace)
import           Data.Char        (toLower, toUpper)
import           Data.Text        (Text)
import qualified Data.Text        as Text

words' :: Text -> [Text]
words' = filter (not . Text.null) . Text.splitOn "_" . Text.toLower

unwords' :: [Text] -> Text
unwords' = Text.intercalate "_"

pascal :: [Text] -> Text
pascal = Text.concat . map capitalise
  where
    capitalise w = case Text.uncons w of
        Just (c, rest) -> Text.cons (toUpper c) (Text.map toLower rest)
        Nothing        -> w

-- | Map @Tox_User_Status@ to @UserStatus@, @Tox_Err_Set_Info@ to
-- @SetInfoError@. Add the short prefix for secondary libraries
-- (@Toxav_Call_Control@ to @AvCallControl@, @Toxav_Err_New@ to @AvNewError@).
enumTypeName :: [Text] -> Text -> Text
enumTypeName nss name = case splitNamespace nss name of
    Nothing -> pascal (words' name)
    Just (ns, bare) -> library ns <> case errorStem nss name of
        Just err -> pascal (words' err) <> "Error"
        Nothing  -> pascal (words' bare)
  where
    library ns = case nss of
        root : _ | ns /= root -> pascal [shortNamespace nss ns]
        _                     -> ""

-- | Convert an enumerator name to PascalCase (@NotFound@).
enumeratorName :: Text -> Text
enumeratorName = pascal . words'

-- | @Friend_Number@ is @FriendNumber@.
idTypeName :: Text -> Text
idTypeName = pascal . words'

-- | @Av_Bit_Rate@ is @AvBitRate@.
unitTypeName :: Text -> Text
unitTypeName = pascal . words'

-- | Convert @Public_Key@ to @PublicKey@ and @Group_Chat_Id@ to @GroupChatId@.
arrayTypeName :: Text -> Text
arrayTypeName = pascal . words'

-- | Strip the library prefix: @tox_friend_get_name@ becomes @friend get name@.
functionWords :: [Text] -> Text -> [Text]
functionWords nss cName = case words' cName of
    p : rest | p `elem` nss -> rest
    other                   -> other
