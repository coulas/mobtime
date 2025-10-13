module Model.Sounds exposing (..)

import Random exposing (Generator)
import Random.List
import Sounds
import Tuple exposing (first)


type alias Sounds =
    { profile : Sounds.Profile
    , unused : ( Sounds.Sound, List Sounds.Sound )
    }


init : Sounds.Profile -> Sounds
init profile =
    { profile = profile
    , unused = Sounds.soundsOf profile
    }


scramble : Sounds -> Generator Sounds
scramble sounds =
    sounds.unused
        |> (\( first, rest ) -> first :: rest)
        |> Random.List.shuffle
        |> Random.map
            (\shuffled ->
                case shuffled of
                    a :: b ->
                        { sounds | unused = ( a, b ) }

                    [] ->
                        sounds
            )


pickSound : Sounds -> ( Sounds.Sound, Generator Sounds )
pickSound sounds =
    case sounds.unused of
        ( pick, [] ) ->
            ( pick, init sounds.profile |> scramble )

        ( pick, first :: rest ) ->
            ( pick, Random.constant { sounds | unused = ( first, rest ) } )
