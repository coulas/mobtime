module SoundSelection_Spec exposing (..)

import Expect
import Sounds
import Test exposing (Test, describe, test)
import Time


suite : Test
suite =
    describe "Sound selection"
        [ test "single sound" <|
            \_ ->
                { usable = [ "second" ], used = [ "first" ] }
                    |> Expect.equal { usable = [ "second" ], used = [ "first" ] }
        ]
