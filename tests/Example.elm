module Example exposing (..)

import EquivalenceRelation exposing (EquivalenceRelation)
import Expect exposing (Expectation)
import Fuzz exposing (Fuzzer, int, list, string)
import Test exposing (..)


canonicalIsReflexive =
    Test.fuzz2
        equivalenceRelationFuzzer
        elementFuzzer
        "Canon(Canon(x)) = Canon(x)"
    <|
        \rel el ->
            let
                canonical : Maybe Int
                canonical =
                    EquivalenceRelation.canonify el rel
            in
            canonical
                |> Maybe.andThen (\c -> EquivalenceRelation.canonify c rel)
                |> Expect.equal canonical


equivalenceRelationFuzzer : Fuzzer (EquivalenceRelation Int)
equivalenceRelationFuzzer =
    Fuzz.list (Fuzz.list Fuzz.int)
        |> Fuzz.map
            (\list ->
                List.foldl
                    EquivalenceRelation.disconnect
                    EquivalenceRelation.empty
                    list
            )


elementFuzzer : Fuzzer Int
elementFuzzer =
    Fuzz.int
