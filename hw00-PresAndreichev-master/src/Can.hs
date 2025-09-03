{-# LANGUAGE EmptyDataDeriving #-}

module Can where

import qualified Binary as B



data LeadingOne
  = TheonlyOne
  | LeadingOne LeadingOne B.Bit
  deriving (Show)

canOne :: LeadingOne
canOne = TheonlyOne

data Can
  = CanZero
  | Canonical LeadingOne
  deriving (Show)

canZero :: Can
canZero = CanZero

snocLeadingOne :: LeadingOne -> B.Bit -> LeadingOne
snocLeadingOne TheonlyOne b          = LeadingOne TheonlyOne b
snocLeadingOne (LeadingOne lo b0) b  = LeadingOne (snocLeadingOne lo b0) b

snoc :: Can -> B.Bit -> Can
snoc CanZero B.Zero     = CanZero
snoc CanZero B.One      = Canonical canOne
snoc (Canonical lo) b   = Canonical (snocLeadingOne lo b)

forgetLeadingOne :: LeadingOne -> B.Binary
forgetLeadingOne TheonlyOne         = B.End B.:. B.One
forgetLeadingOne (LeadingOne lo b)  = forgetLeadingOne lo B.:. b

forget :: Can -> B.Binary
forget CanZero        = B.End
forget (Canonical lo) = forgetLeadingOne lo

canonicalise :: B.Binary -> Can
canonicalise B.End       = CanZero
canonicalise (xs B.:. b) =
  case canonicalise xs of
    CanZero ->
      case b of
        B.Zero -> CanZero
        B.One  -> Canonical canOne
    Canonical lo -> Canonical (snocLeadingOne lo b)