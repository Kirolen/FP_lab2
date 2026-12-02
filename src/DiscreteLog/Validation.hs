module DiscreteLog.Validation (validateProblem, describeError) where

import DiscreteLog.Types (ValidationError (..), validateProblem)

describeError :: ValidationError -> String
describeError ModulusTooSmall = "Modulus must be at least 2."
describeError ModulusNotPrime = "Modulus must be prime."
describeError BaseOutOfRange = "Base must satisfy 1 <= g < p."
describeError TargetOutOfRange = "Target must satisfy 1 <= h < p."
