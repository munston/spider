-- | Per-gear mutation probing: proving every component is actually defended.
--
-- The gearbox already asks whether the declared links are coherent. That is a
-- statement about the tokens, not about the gears: a gear can be declared,
-- loaded and counted while no link constrains it at all. Such a gear is
-- decoration. The implementation behind it could be replaced by a mock and the
-- gearbox would still report coherent, which is precisely the failure the
-- examination exists to prevent.
--
-- The probe is destructive by design. Each gear is blanked in turn and the
-- coherence failures are recounted; a gear whose erasure changes nothing is
-- inert and is named. Blanking rather than deleting matters, because a deleted
-- gear fails its links for the trivial reason that it is absent, whereas a
-- blanked one is still present and still looked up -- so what fails is the
-- token agreement itself, which is the thing the decision actually asserts.
--
-- Comparison is against the live baseline rather than against zero. A gearbox
-- that already has failures -- a missing gear, a broken link -- would otherwise
-- make every gear look load-bearing, since the failure list is non-empty no
-- matter which one is blanked. Requiring the count to rise keeps the question
-- honest whatever state the rest of the gearbox is in.
module LlambdaBuilds.Gearbox.Mutation where

import LlambdaBuilds.Gearbox

-- | Replace one gear's text with nothing, leaving the rest intact.
blankGear :: String -> [(String, String)] -> [(String, String)]
blankGear target texts =
  [if label == target then (label, "") else (label, text) | (label, text) <- texts]

-- | Gears whose erasure breaks nothing, and which therefore defend nothing.
gearboxInertGears :: GearboxMaturity -> [String]
gearboxInertGears maturity =
  let texts = maturityGearTexts maturity
      baseline = length (gearboxCoherenceFailures texts)
      damage label = length (gearboxCoherenceFailures (blankGear label texts))
   in [label | (label, _) <- texts, damage label <= baseline]

-- | Every declared gear is load-bearing.
--
-- Stronger than blanking a single chosen gear: that shows the gearbox can
-- detect one mock, this shows there is no component at which a mock would go
-- unnoticed. An empty gearbox is not defended, so it does not pass.
gearboxEveryGearLoadBearing :: GearboxMaturity -> Bool
gearboxEveryGearLoadBearing maturity =
  not (null (maturityGearTexts maturity)) && null (gearboxInertGears maturity)
