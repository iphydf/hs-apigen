{-# LANGUAGE OverloadedStrings #-}
-- | Toxcore API facts that apigen cannot parse from the headers yet. Remove an
-- entry once the header encodes it.
module Apigen.Facts
    ( minimumSizes
    , secretArrays
    , arrayPrefixes
    , enumValuedParams
    , failureReturns
    , idDestructors
    , alwaysOnOptions
    , lockingOptions
    , secretBytes
    , unixTimes
    , specialValues
    , meaningfulNulls
    , millisecondDurations
    ) where

import           Data.Text (Text)

-- | Array parameters with a minimum header byte count, mapped to the failure
-- result (error enumerator or @false@) for shorter inputs.
minimumSizes :: [((Text, Text), Text)]
minimumSizes =
    [ (("tox_get_salt", "ciphertext"), "TOX_ERR_GET_SALT_BAD_FORMAT")
    , (("tox_is_data_encrypted", "data"), "false")
    ]

-- | List of secret byte array types to wipe.
secretArrays :: [Text]
secretArrays = ["Tox_Secret_Key"]

-- | Byte array types that start with another byte array type (e.g. a Tox
-- address is the public key followed by the nospam and a checksum).
arrayPrefixes :: [(Text, Text)]
arrayPrefixes = [("Tox_Address", "Tox_Public_Key")]

-- | Integer parameters that accept enum values and custom client values.
enumValuedParams :: [((Text, Text), Text)]
enumValuedParams =
    [ (("tox_file_send", "kind"), "Tox_File_Kind")
    , (("tox_file_recv_cb", "kind"), "Tox_File_Kind")
    , (("tox_event_file_recv", "kind"), "Tox_File_Kind")
    , (("toxav_call_state_cb", "state"), "Toxav_Friend_Call_State")
    ]

-- | Functions mapped to the integer returned on failure (success returns a
-- result or 0).
failureReturns :: [(Text, Integer)]
failureReturns =
    [ ("toxav_add_av_groupchat", -1)
    , ("toxav_join_av_groupchat", -1)
    , ("toxav_group_send_audio", -1)
    , ("toxav_groupchat_enable_av", -1)
    , ("toxav_groupchat_disable_av", -1)
    ]

-- | Destructor functions that invalidate an ID.
idDestructors :: [Text]
idDestructors = ["tox_friend_delete", "tox_conference_delete", "tox_group_leave"]

-- | Options that make C copy input strings and bytes instead of borrowing them.
-- Bindings that do not keep input buffers alive enable these. C++ disables them
-- because options outlive the call and C does not wipe copied secrets, and
-- Haskell disables them because scoped buffers outlive the action. Remove once
-- this becomes default C behaviour.
alwaysOnOptions :: [Text]
alwaysOnOptions = ["experimental_owned_data"]

-- | Options that enable C-level locking because caller-run toxav threads can
-- call into Tox concurrently. Bindings still restrict handles to a single
-- thread (Go skips this and shares one mutex across Tox and toxav). Remove
-- once toxav stops calling into Tox.
lockingOptions :: [Text]
lockingOptions = ["experimental_thread_safety"]

-- | List of functions handling secret buffers that bindings must wipe (savedata
-- contains the secret key, and decryption yields plaintext).
secretBytes :: [Text]
secretBytes =
    [ "tox_get_savedata"
    , "tox_options_set_savedata_data"
    , "tox_pass_decrypt"
    , "tox_pass_key_decrypt"
    ]

-- | Functions returning a Unix time in seconds.
unixTimes :: [Text]
unixTimes = ["tox_friend_get_last_online", "tox_conference_offline_peer_get_last_active"]

-- | Values with a special meaning. A file of unknown size is sent with a size
-- of @UINT64_MAX@.
specialValues :: [((Text, Text), (Text, Text))]
specialValues = [(("tox_file_send", "file_size"), ("unknown", "UINT64_MAX"))]

-- | Parameters where NULL is meaningful (e.g. a file sent with a NULL ID gets
-- a random one).
meaningfulNulls :: [(Text, Text)]
meaningfulNulls = [("tox_file_send", "file_id")]

-- | Functions returning a duration in milliseconds.
millisecondDurations :: [Text]
millisecondDurations = ["tox_iteration_interval", "toxav_iteration_interval"]
