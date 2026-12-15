module Spec.Bucket (allTests) where

import Data.Aeson.Types (Value (..))
import Data.Function ((&))
import Test.HUnit

import LaunchDarkly.Server.Context (makeContext, makeMultiContext, withAttribute)
import LaunchDarkly.Server.Evaluate
import LaunchDarkly.Server.Features

testBucketUserByKey :: Test
testBucketUserByKey =
    TestList
        [ TestCase $ assertEqual "bucket one" (Just 0.42157587) (bucketContext (makeContext "userKeyA" "user") (Just "user") "hashKey" "key" "saltyA" Nothing)
        , TestCase $ assertEqual "bucket two" (Just 0.6708485) (bucketContext (makeContext "userKeyB" "user") (Just "user") "hashKey" "key" "saltyA" Nothing)
        , TestCase $ assertEqual "bucket three" (Just 0.10343106) (bucketContext (makeContext "userKeyC" "user") (Just "user") "hashKey" "key" "saltyA" Nothing)
        ]

testBucketUserByUnknownKind :: Test
testBucketUserByUnknownKind =
    TestList
        [ TestCase $ assertEqual "bucket one" (Just 0.42157587) (bucketContext (makeContext "userKeyA" "user") (Just "user") "hashKey" "key" "saltyA" Nothing)
        , TestCase $ assertEqual "bucket one" Nothing (bucketContext (makeContext "userKeyA" "org") (Just "user") "hashKey" "key" "saltyA" Nothing)
        , TestCase $ assertEqual "bucket one" Nothing (bucketContext (makeContext "userKeyA" "user") (Just "org") "hashKey" "key" "saltyA" Nothing)
        ]

testBucketUserWithSeed :: Test
testBucketUserWithSeed =
    TestList
        [ TestCase $ assertEqual "bucket one" (Just 0.09801207) (bucketContext (makeContext "userKeyA" "user") (Just "user") "hashKey" "key" "saltyA" (Just 61))
        , TestCase $ assertEqual "bucket two" (Just 0.14483777) (bucketContext (makeContext "userKeyB" "user") (Just "user") "hashKey" "key" "saltyA" (Just 61))
        , TestCase $ assertEqual "bucket three" (Just 0.9242641) (bucketContext (makeContext "userKeyC" "user") (Just "user") "hashKey" "key" "saltyA" (Just 61))
        ]

testBucketUserByIntAttr :: Test
testBucketUserByIntAttr =
    TestList
        [ TestCase $ assertEqual "intAttr" (Just 0.54771423) $ bucketContext (makeContext "userKeyD" "user" & withAttribute "intAttr" (Number 33333)) (Just "user") "hashKey" "intAttr" "saltyA" Nothing
        , TestCase $ assertEqual "stringAttr" (Just 0.54771423) $ bucketContext (makeContext "userKeyD" "user" & withAttribute "stringAttr" (String "33333")) (Just "user") "hashKey" "stringAttr" "saltyA" Nothing
        ]

testBucketUserByFloatAttrNotAllowed :: Test
testBucketUserByFloatAttrNotAllowed = (~=?) (Just 0) $ bucketContext (makeContext "userKeyE" "user" & withAttribute "floatAttr" (Number 999.999)) (Just "user") "hashKey" "floatAttr" "saltyA" Nothing

testBucketUserByFloatAttrThatIsReallyAnIntIsAllowed :: Test
testBucketUserByFloatAttrThatIsReallyAnIntIsAllowed = (~=?) (Just 0.54771423) $ bucketContext (makeContext "userKeyE" "user" & withAttribute "floatAttr" (Number 33333)) (Just "user") "hashKey" "floatAttr" "saltyA" Nothing

testVariationIndexForUser :: Test
testVariationIndexForUser = TestCase $ do
    assertEqual "test" (Just 0, False) $ variationIndexForContext rollout (makeContext "userKeyA" "user") "hashKey" "saltyA"
    assertEqual "test" (Just 1, True) $ variationIndexForContext rollout (makeContext "userKeyB" "user") "hashKey" "saltyA"
    assertEqual "test" (Just 0, False) $ variationIndexForContext rollout (makeContext "userKeyC" "user") "hashKey" "saltyA"
  where
    rollout =
        VariationOrRollout
            { variation = Nothing
            , rollout =
                Just
                    Rollout
                        { bucketBy = Nothing
                        , seed = Nothing
                        , kind = RolloutKindExperiment
                        , contextKind = Just "user"
                        , variations =
                            [ WeightedVariation
                                { variation = 0
                                , weight = 60000
                                , untracked = True
                                }
                            , WeightedVariation
                                { variation = 1
                                , weight = 40000
                                , untracked = False
                                }
                            ]
                        }
            }

testVariationIndexSkipsZeroWeightsForMissingContextKind :: Test
testVariationIndexSkipsZeroWeightsForMissingContextKind =
    TestList
        [ TestCase $ assertEqual "single-kind rollout" (Just 1, False) $ variationIndexForContext (rollout RolloutKindRollout Nothing) single "hashKey" "saltyA"
        , TestCase $ assertEqual "multi-kind rollout" (Just 1, False) $ variationIndexForContext (rollout RolloutKindRollout Nothing) multi "hashKey" "saltyA"
        , TestCase $ assertEqual "single-kind experiment" (Just 1, False) $ variationIndexForContext (rollout RolloutKindExperiment (Just 61)) single "hashKey" "saltyA"
        , TestCase $ assertEqual "multi-kind experiment" (Just 1, False) $ variationIndexForContext (rollout RolloutKindExperiment (Just 61)) multi "hashKey" "saltyA"
        ]
  where
    single = makeContext "userKeyA" "user"
    multi = makeMultiContext [makeContext "userKeyA" "user", makeContext "otherKey" "other"]
    weighted v w = WeightedVariation {variation = v, weight = w, untracked = False}
    rollout k s =
        VariationOrRollout
            { variation = Nothing
            , rollout =
                Just
                    Rollout
                        { bucketBy = Nothing
                        , seed = s
                        , kind = k
                        , contextKind = Just "org"
                        , variations = [weighted 0 0, weighted 2 0, weighted 1 100000]
                        }
            }

allTests :: Test
allTests =
    TestList
        [ testBucketUserByKey
        , testBucketUserByUnknownKind
        , testBucketUserWithSeed
        , testBucketUserByIntAttr
        , testBucketUserByFloatAttrNotAllowed
        , testBucketUserByFloatAttrThatIsReallyAnIntIsAllowed
        , testVariationIndexForUser
        , testVariationIndexSkipsZeroWeightsForMissingContextKind
        ]
