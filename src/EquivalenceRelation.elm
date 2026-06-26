module EquivalenceRelation exposing (EquivalenceRelation, canonify, disconnect, empty)

import BiDict exposing (BiDict)
import Dict exposing (Dict)
import Set exposing (Set)


type
    EquivalenceRelation a
    -- The Int is the next free index
    = EquivalenceRelation Int (BiDict a Int)


empty : EquivalenceRelation a
empty =
    EquivalenceRelation 0 BiDict.empty


canonify :
    comparable
    -> EquivalenceRelation comparable
    -> Maybe comparable
canonify k (EquivalenceRelation _ dict) =
    case BiDict.get k dict of
        Just class ->
            case BiDict.inverseGet class dict of
                Just ( canonical, _ ) ->
                    Just canonical

                Nothing ->
                    Nothing

        Nothing ->
            Nothing


disconnect :
    List comparable
    -> EquivalenceRelation comparable
    -> EquivalenceRelation comparable
disconnect list rel =
    disconnectHelper list Set.empty rel


disconnectHelper :
    List comparable
    -> Set comparable
    -> EquivalenceRelation comparable
    -> EquivalenceRelation comparable
disconnectHelper queue done ((EquivalenceRelation next dict) as rel) =
    case queue of
        [] ->
            rel

        h :: t ->
            if Set.member h done then
                disconnectHelper t done rel

            else
                let existing = BiDict.get h dict
                
                ()
