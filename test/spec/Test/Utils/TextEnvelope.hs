-- | Reading the text envelopes written by @cardano-cli@.
module Test.Utils.TextEnvelope
    ( readEnvelopeBytes
    , decodeHex
    )
where

import Data.ByteArray.Encoding
    ( Base (Base16)
    , convertFromBase
    )
import Data.ByteString
    ( ByteString
    )
import Data.Map.Strict
    ( Map
    )
import Data.Text
    ( Text
    )
import Prelude

import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import qualified Data.Text.Encoding as T

-- | The bytes under @cborHex@.
readEnvelopeBytes :: FilePath -> IO ByteString
readEnvelopeBytes path = do
    decoded <- Aeson.eitherDecodeFileStrict' path
    case decoded :: Either String (Map Text Text) of
        Left e -> fail $ path <> ": " <> e
        Right envelope -> case Map.lookup "cborHex" envelope of
            Nothing -> fail $ path <> ": no cborHex"
            Just hex ->
                either (fail . ((path <> ": ") <>)) pure
                    $ decodeHex
                    $ T.encodeUtf8 hex

-- | The bytes a base16 text stands for, or why it stands for none.
decodeHex :: ByteString -> Either String ByteString
decodeHex = convertFromBase Base16
