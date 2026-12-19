{-# LANGUAGE OverloadedStrings #-}
-- | Go names for C names.
module Apigen.Language.Go.Names
    ( words'
    , pascal
    , camel
    , phrase
    , errorTypeName
    , errorValueName
    ) where

import           Apigen.Namespace (errorStem)
import           Data.Char        (toLower, toUpper)
import           Data.Maybe       (fromMaybe)
import           Data.Set         (Set)
import qualified Data.Set         as Set
import           Data.Text        (Text)
import qualified Data.Text        as Text

-- | Split a C name into lower-case words: @FRIEND_ADD@ is @friend@ and @add@.
words' :: Text -> [Text]
words' = filter (not . Text.null) . Text.splitOn "_" . Text.toLower

-- | Join words into an exported name: @FileByID@.
pascal :: [Text] -> Text
pascal = Text.concat . map goWord

-- | Join words into an unexported name: @fileByID@.
camel :: [Text] -> Text
camel []       = ""
camel (w : ws) = w <> pascal ws

-- | Join words into a phrase for a message: @friend add@.
phrase :: [Text] -> Text
phrase = Text.unwords

goWord :: Text -> Text
goWord w
    | Text.toUpper w `Set.member` initialisms = Text.toUpper w
    | otherwise = case Text.uncons w of
        Just (c, rest) -> Text.cons (toUpper c) (Text.map toLower rest)
        Nothing        -> w

-- | Initialisms that Go writes in upper case. This is the list staticcheck
-- uses for ST1003.
initialisms :: Set Text
initialisms = Set.fromList
    [ "ACL", "AMQP", "API", "ASCII", "CPU", "CSS", "DB", "DNS", "EOF", "GID"
    , "GUID", "HTML", "HTTP", "HTTPS", "ID", "IP", "JSON", "QPS", "RAM", "RPC"
    , "RTP", "SIP", "SLA", "SMTP", "SQL", "SSH", "TCP", "TLS", "TS", "TTL"
    , "UDP", "UI", "UID", "URI", "URL", "UTF8", "UUID", "VM", "XML", "XMPP"
    , "XSRF", "XSS"
    ]

-- | Get the Go type of an error enum: @Lib_Err_Friend_Add@ is
-- @FriendAddError@.
errorTypeName :: [Text] -> Text -> Text
errorTypeName nss name = pascal (words' (errorStemOf nss name)) <> "Error"

-- | Get the Go constant of an error: @LIB_ERR_FRIEND_ADD_TOO_LONG@ is
-- @ErrFriendAddTooLong@.
errorValueName :: [Text] -> Text -> Text -> Text
errorValueName nss name member = "Err" <> pascal (words' (errorStemOf nss name) ++ words' member)

errorStemOf :: [Text] -> Text -> Text
errorStemOf nss name = fromMaybe name (errorStem nss name)
