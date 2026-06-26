module BiDict exposing (BiDict, empty, get, inverseGet)

import Dict exposing (Dict)
import Set exposing (Set)


type BiDict k v
    = BiDict (Dict k v) (Dict v ( k, Set k ))


empty : BiDict k v
empty =
    BiDict Dict.empty Dict.empty


get : comparable -> BiDict comparable v -> Maybe v
get k (BiDict dict _) =
    Dict.get k dict


inverseGet : comparable -> BiDict k comparable -> Maybe ( k, Set k )
inverseGet v (BiDict _ dict) =
    Dict.get v dict
