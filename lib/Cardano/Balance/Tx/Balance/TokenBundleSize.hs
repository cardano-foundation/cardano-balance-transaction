-- | Assessing sizes of token bundles
module Cardano.Balance.Tx.Balance.TokenBundleSize
    ( TokenBundleSizeAssessor (..)
    , mkTokenBundleSizeAssessor
    , computeTokenBundleSerializedLengthBytes
    )
where

import Cardano.Balance.Tx.Balance.CoinSelection
    ( fromCSTokenBundle
    )
import Cardano.Balance.Tx.Eras
    ( IsRecentEra
    )
import Cardano.Balance.Tx.Tx
    ( PParams
    , Value
    , Version
    )
import Cardano.CoinSelection.Size
    ( TokenBundleSizeAssessment (..)
    , TokenBundleSizeAssessor (..)
    )
import Cardano.Ledger.Api
    ( ppMaxValSizeL
    , ppProtocolVersionL
    )
import Cardano.Ledger.BaseTypes
    ( ProtVer (pvMajor)
    )
import Cardano.Ledger.Binary
    ( serialize
    )
import Control.Lens
    ( (^.)
    )
import Data.IntCast
    ( intCastMaybe
    )
import Prelude

import qualified Cardano.Balance.Tx.Primitive as W
import qualified Cardano.Balance.Tx.Primitive.Convert as Convert
import qualified Data.ByteString.Lazy as BL

{- | Assesses a token bundle size in relation to the maximum size that can be
  included in a transaction output.

See 'TokenBundleSizeAssessor' for the expected properties of this function.

Precondition: every asset name of an assessed bundle is at most 32
bytes.
-}
mkTokenBundleSizeAssessor
    :: (IsRecentEra era)
    => PParams era
    -> TokenBundleSizeAssessor
mkTokenBundleSizeAssessor pp = TokenBundleSizeAssessor $ \csBundle ->
    let tb = fromCSTokenBundle csBundle
    in  if computeTokenBundleSerializedLengthBytes tb ver > maxValSize
            then TokenBundleSizeExceedsLimit
            else TokenBundleSizeWithinLimit
  where
    maxValSize :: W.TxSize
    maxValSize = W.TxSize $ fromIntegral $ pp ^. ppMaxValSizeL

    ver :: Version
    ver = pvMajor $ pp ^. ppProtocolVersionL

{- | The size of the bundle serialized as a ledger value.

Precondition: every asset name is at most 32 bytes.
-}
computeTokenBundleSerializedLengthBytes
    :: W.TokenBundle
    -> Version
    -> W.TxSize
computeTokenBundleSerializedLengthBytes tb ver = serSize (Convert.toLedgerTokenBundle tb)
  where
    serSize :: Value -> W.TxSize
    serSize v =
        maybe err W.TxSize
            . intCastMaybe
            . BL.length
            $ serialize ver v
      where
        err = error $ "negative serialized size of value: " <> show v
