{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Finite.TypeLits
    ( ConvertNat
    , getSNat
    ) where

import Data.Type.Equality ((:~:) (..))
import Finite
import qualified GHC.TypeNats as GHC
import Numeric.Natural
import Unsafe.Coerce (unsafeCoerce)

type family ConvertNat (n :: GHC.Nat) :: Nat where
    ConvertNat 0 = Z
    ConvertNat n = S (ConvertNat (n GHC.- 1))

getSNat :: forall n proxy. (GHC.KnownNat n) => proxy n -> SNat (ConvertNat n)
getSNat _ =
    withSNat (GHC.fromSNat $ GHC.natSing @n) $ \(sn :: SNat k) ->
        case (unsafeCoerce Refl :: k :~: ConvertNat n) of
            Refl -> sn
  where
    withSNat :: Natural -> (forall m. SNat m -> r) -> r
    withSNat 0 k = k SZ
    withSNat n k = withSNat (n - 1) (\sn -> k (SS sn))
