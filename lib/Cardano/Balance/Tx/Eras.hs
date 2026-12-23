{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

{- |
Copyright: © 2024 Cardano Foundation
License: Apache-2.0

Recent eras.
-}
module Cardano.Balance.Tx.Eras
    ( Conway
    , Dijkstra
    , LatestLedgerEra
    , RecentEra (..)
    , IsRecentEra (..)
    , MaybeInRecentEra (..)
    , RecentEraConstraints
    , AnyRecentEra (..)
    , allRecentEras
    , InAnyRecentEra (..)
    , toInAnyRecentEra
    ) where

import Cardano.Ledger.Allegra.Scripts
    ( AllegraEraScript
    )
import Cardano.Ledger.Alonzo.Plutus.Context
    ( ContextError
    , EraPlutusContext
    )
import Cardano.Ledger.Alonzo.Plutus.TxInfo
    ( AlonzoContextError
    )
import Cardano.Ledger.Alonzo.Scripts
    ( AlonzoEraScript
    , AlonzoScript (..)
    )
import Cardano.Ledger.Alonzo.TxWits
    ( AlonzoTxWits
    )
import Cardano.Ledger.Alonzo.UTxO
    ( AlonzoEraUTxO
    , AlonzoScriptsNeeded
    )
import Cardano.Ledger.Api
    ( ConwayEra
    , DijkstraEra
    )
import Cardano.Ledger.Api.UTxO
    ( EraUTxO (ScriptsNeeded)
    )
import Cardano.Ledger.BaseTypes
    ( Inject
    )
import Cardano.Ledger.Mary
    ( MaryValue
    )
import Cardano.Ledger.Shelley.API.Mempool
    ( ApplyTx
    )
import Data.Aeson
    ( FromJSON
    , ToJSON
    )
import Data.Function
    ( on
    )
import Data.Generics.Labels
    (
    )
import Data.Kind
    ( Type
    )
import Data.Maybe
    ( isJust
    )
import Data.Set
    ( Set
    )
import Data.Type.Equality
    ( TestEquality (testEquality)
    , (:~:) (Refl)
    )
import Data.Typeable
    ( Typeable
    )
import Prelude

import qualified Cardano.Ledger.Alonzo.Core as Alonzo
import qualified Cardano.Ledger.Api as Ledger
import qualified Cardano.Ledger.Babbage.TxBody as Babbage
import qualified Cardano.Ledger.Core as Core
import Cardano.Ledger.Hashes
    ( SafeToHash
    )
import Cardano.Ledger.MemoBytes
    ( EqRaw
    )
import qualified Cardano.Ledger.Shelley.UTxO as Shelley
import qualified Data.Set as Set

--------------------------------------------------------------------------------
-- Eras
--------------------------------------------------------------------------------

-- | Type alias for backward compatibility
type Conway = ConwayEra

-- | Type alias for the Dijkstra era
type Dijkstra = DijkstraEra

type LatestLedgerEra = DijkstraEra

--------------------------------------------------------------------------------
-- RecentEra
--------------------------------------------------------------------------------

{- | We define the term "recent era" to mean one of the /two most recent eras/.
This represents eras we care constructing transactions for.

=== Why /two/ eras?

To have the same software constructing transactions just before and just
after a hard-fork, we need to, for a time, support two eras.

=== 'RecentEra' the value vs 'IsRecentEra' the class

We keep track of the era on the type-level, and our code is mostly
polymorphic in the era. In order to simplify such code, we impose the
following two guidelines:

1. For any type declaration that mentions the era type parameter, you SHOULD
add a type class constraint IsRecentEra era. (Think of this step as adding a
type signature 'era : IsRecent'.)

2. For any declaration that depends on era, but does not mention era in the
type, you SHOULD add a value-level argument of type RecentEra era in order
to disambiguate the type and AVOID the use of AllowAmbiguousTypes. (In old
Haskell code, the Proxy type was often used for this purpose.) In most other
cases, you SHOULD NOT add a value-level argument.

DO:

@@
isBabbageOnwards   :: IsRecentEra era => BabbageEraOnwards era
signTxByAlice      :: IsRecentEra era => Tx era -> Tx era
makeAndSerializeTx :: IsRecentEra era => RecentEra era -> Intent -> ByteString
@@

DON'T:

@@
   -- The type class constraint is necessary
isBabbageOnwards   :: RecentEra era -> BabbageEraOnwards era
   -- The value-level argument is probaby superfluous
signTxByAlice      :: IsRecentEra era => RecentEra era -> Tx era -> Tx era
   -- This type is ambiguous
makeAndSerializeTx :: IsRecentEra era => Intent -> ByteString
@@
-}
data RecentEra era where
    RecentEraConway :: RecentEra Conway
    RecentEraDijkstra :: RecentEra Dijkstra

deriving instance Eq (RecentEra era)
deriving instance Show (RecentEra era)

instance TestEquality RecentEra where
    testEquality RecentEraConway RecentEraConway = Just Refl
    testEquality RecentEraDijkstra RecentEraDijkstra = Just Refl
    testEquality RecentEraConway RecentEraDijkstra = Nothing
    testEquality RecentEraDijkstra RecentEraConway = Nothing

-- | C.f. 'RecentEra'
class
    ( Typeable era
    , RecentEraConstraints era
    ) =>
    IsRecentEra era
    where
    recentEra :: RecentEra era

{- | Convenient constraints. Constraints may be dropped as we move to new eras.

Adding too many constraints shouldn't be a concern as the point of
'RecentEra' is to work with a small closed set of eras, anyway.
-}
type RecentEraConstraints era =
    ( Core.Era era
    , Core.EraTx era
    , Core.Script era ~ AlonzoScript era
    , Core.EraTxOut era
    , Core.EraTxCert era
    , Core.Value era ~ MaryValue
    , Core.TxWits era ~ AlonzoTxWits era
    , Alonzo.AlonzoEraPParams era
    , Ledger.AlonzoEraTx era
    , ScriptsNeeded era ~ AlonzoScriptsNeeded era
    , AlonzoEraScript era
    , Eq (Core.TxOut era)
    , Babbage.BabbageEraTxBody era
    , Alonzo.AlonzoEraTxBody era
    , Shelley.EraUTxO era
    , AlonzoEraUTxO era
    , Core.EraTxCert era
    , Show (Core.TxOut era)
    , Show (Core.PParams era)
    , Show (AlonzoScript era)
    , EraPlutusContext era
    , AllegraEraScript era
    , -- EqRaw (NativeScript era) is not a superclass of EraScript but is
      -- required by downstream consumers (cardano-wallet) when GHC resolves
      -- the full superclass chain through EraTx/EraTxWits/EraScript.
      -- All recent eras (Conway, Dijkstra) have this instance.
      EqRaw (Core.NativeScript era)
    , SafeToHash (Core.NativeScript era)
    , -- Since cardano-ledger-core 1.22, EraTxWits has ToJSON, FromJSON and
      -- NFData superclasses. With 'Core.TxWits era ~ AlonzoTxWits era' GHC
      -- needs the instance for the redeemer pointers, which is not entailed
      -- by any class above.
      FromJSON (Alonzo.PlutusPurpose Alonzo.AsIx era)
    , ToJSON (Alonzo.PlutusPurpose Alonzo.AsIx era)
    , -- Since cardano-ledger-alonzo 1.18, evaluating execution units
      -- (evalTxExUnits and its relatives) requires every era's context error
      -- to embed the Alonzo one.
      Inject (AlonzoContextError era) (ContextError era)
    , -- Since cardano-ledger-alonzo 1.19, evaluating execution units
      -- also builds the annotated transaction of the era.
      ApplyTx era
    )

instance IsRecentEra Conway where
    recentEra = RecentEraConway

instance IsRecentEra Dijkstra where
    recentEra = RecentEraDijkstra

data MaybeInRecentEra (thing :: Type -> Type)
    = InNonRecentEraByron
    | InNonRecentEraShelley
    | InNonRecentEraAllegra
    | InNonRecentEraMary
    | InNonRecentEraAlonzo
    | InNonRecentEraBabbage
    | InRecentEraConway (thing Conway)
    | InRecentEraDijkstra (thing Dijkstra)

deriving instance
    (Eq (a Conway), (Eq (a Dijkstra)))
    => Eq (MaybeInRecentEra a)
deriving instance
    (Show (a Conway), (Show (a Dijkstra)))
    => Show (MaybeInRecentEra a)

-- | An existential type like 'AnyCardanoEra', but for 'RecentEra'.
data AnyRecentEra where
    AnyRecentEra
        :: (IsRecentEra era) -- Provide class constraint
        => RecentEra era -- and explicit value.
        -> AnyRecentEra -- and that's it.

instance Enum AnyRecentEra where
    fromEnum (AnyRecentEra RecentEraConway) = 0
    fromEnum (AnyRecentEra RecentEraDijkstra) = 1
    toEnum 0 = AnyRecentEra RecentEraConway
    toEnum 1 = AnyRecentEra RecentEraDijkstra
    toEnum n =
        error $
            "AnyRecentEra.toEnum: "
                <> show n
                <> " doesn't correspond to a recent era."

instance Bounded AnyRecentEra where
    minBound = AnyRecentEra RecentEraConway
    maxBound = AnyRecentEra RecentEraDijkstra

instance Ord AnyRecentEra where
    compare = compare `on` fromEnum

instance Show AnyRecentEra where
    show (AnyRecentEra era) = "AnyRecentEra " <> show era

instance Eq AnyRecentEra where
    AnyRecentEra e1 == AnyRecentEra e2 =
        isJust $ testEquality e1 e2

-- | The complete set of recent eras.
allRecentEras :: Set AnyRecentEra
allRecentEras = Set.fromList [minBound .. maxBound]

data InAnyRecentEra thing
    = InConway (thing Conway)
    | InDijkstra (thing Dijkstra)

deriving instance
    (Show (thing Conway), (Show (thing Dijkstra)))
    => Show (InAnyRecentEra thing)
deriving instance
    (Eq (thing Conway), (Eq (thing Dijkstra)))
    => Eq (InAnyRecentEra thing)

toInAnyRecentEra
    :: forall era thing
     . (IsRecentEra era) => thing era -> InAnyRecentEra thing
toInAnyRecentEra thing = case recentEra @era of
    RecentEraConway -> InConway thing
    RecentEraDijkstra -> InDijkstra thing
