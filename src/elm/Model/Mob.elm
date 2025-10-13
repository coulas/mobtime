module Model.Mob exposing (Mob, TimePassedResult, assignRoles, evolve, evolveMany, evolve_, init, timePassed, withSounds)

import Lib.Alarm
import Lib.Duration as Duration exposing (Duration)
import Lib.ListExtras exposing (uncons)
import Model.Clock exposing (ClockState(..))
import Model.Events as Events
import Model.MobName exposing (MobName)
import Model.Mobber exposing (Mobber)
import Model.Mobbers as Mobbers exposing (Mobbers)
import Model.Role exposing (Role)
import Model.Roles
import Model.Sounds as Sounds exposing (Sounds)
import Random
import Sounds
import Time


type alias Mob =
    { name : MobName
    , clock : ClockState
    , turnLength : Duration
    , pomodoro : ClockState
    , pomodoroLength : Duration
    , mobbers : Mobbers
    , roles : Model.Roles.Roles
    , sounds : Sounds
    , extremeMode : Bool
    }


init : MobName -> Mob
init mob =
    { name = mob
    , clock = Off
    , turnLength = defaultTurnLength
    , pomodoro = Off
    , pomodoroLength = defaultPomodoroLength
    , mobbers = Mobbers.empty
    , roles = Model.Roles.default
    , sounds = Sounds.init Sounds.ClassicWeird
    , extremeMode = False
    }


withSounds : Sounds -> Mob -> Mob
withSounds sounds mob =
    { mob | sounds = sounds }


defaultTurnLength : Duration
defaultTurnLength =
    Duration.ofMinutes 8


defaultPomodoroLength : Duration
defaultPomodoroLength =
    Duration.ofMinutes 25


type alias TimePassedResult =
    { updated : Mob
    , turnEvent : Model.Clock.Event
    }


timePassed : Time.Posix -> Mob -> TimePassedResult
timePassed now state =
    let
        ( clock, event ) =
            Model.Clock.timePassed now state.clock
    in
    { updated = { state | clock = clock }
    , turnEvent = event
    }


evolve : Events.Event -> Msgs msg -> Mob -> ( Mob, Cmd msg )
evolve event msgs state =
    evolve_ event msgs ( state, Cmd.none )


type alias Msgs msg =
    { onSoundScrambled : Sounds -> msg }


evolve_ : Events.Event -> Msgs msg -> ( Mob, Cmd msg ) -> ( Mob, Cmd msg )
evolve_ event msgs ( state, previousCommand ) =
    case event of
        Events.Clock clockEvent ->
            evolveClock clockEvent state

        Events.ChangedRoles roles ->
            ( { state | roles = roles }
            , previousCommand
            )

        Events.AddedMobber mobber ->
            ( { state | mobbers = Mobbers.add mobber state.mobbers }
            , previousCommand
            )

        Events.DeletedMobber mobber ->
            ( { state | mobbers = Mobbers.delete mobber state.mobbers }
            , previousCommand
            )

        Events.RotatedMobbers ->
            ( { state | mobbers = Mobbers.rotate state.mobbers }
            , previousCommand
            )

        Events.ShuffledMobbers mobbers ->
            ( { state | mobbers = Mobbers.merge mobbers state.mobbers }
            , previousCommand
            )

        Events.TurnLengthChanged turnLength ->
            ( { state | turnLength = turnLength }
            , previousCommand
            )

        Events.SelectedMusicProfile profile ->
            let
                sounds =
                    Sounds.init profile
            in
            ( { state | sounds = sounds }
            , Cmd.batch
                [ Sounds.scramble sounds
                    |> Random.generate msgs.onSoundScrambled
                , previousCommand
                ]
            )

        Events.Unknown _ ->
            ( state
            , previousCommand
            )

        Events.PomodoroStopped ->
            ( { state | pomodoro = Off }
            , previousCommand
            )

        Events.PomodoroLengthChanged duration ->
            ( { state | pomodoroLength = duration }
            , previousCommand
            )

        Events.ExtremeModeChanged extreme ->
            ( { state | extremeMode = extreme }
            , previousCommand
            )


evolveMany : List Events.Event -> Msgs msg -> Mob -> ( Mob, Cmd msg )
evolveMany events msgs model =
    evolveMany_ events msgs ( model, Cmd.none )


evolveMany_ : List Events.Event -> Msgs msg -> ( Mob, Cmd msg ) -> ( Mob, Cmd msg )
evolveMany_ events msgs previous =
    case uncons events of
        ( Nothing, _ ) ->
            previous

        ( Just first, others ) ->
            evolveMany_ others msgs (evolve_ first msgs previous)


evolveClock : Events.ClockEvent -> Mob -> ( Mob, Cmd msg )
evolveClock event state =
    case ( event, state.clock ) of
        ( Events.Started started, Off ) ->
            ( { state
                | clock =
                    On
                        { end = Duration.addToTime started.length started.time
                        , length = started.length
                        , ended = False
                        }
                , pomodoro =
                    case state.pomodoro of
                        On _ ->
                            state.pomodoro

                        Off ->
                            On
                                { end = Duration.addToTime state.pomodoroLength started.time
                                , length = state.pomodoroLength
                                , ended = False
                                }
              }
            , Lib.Alarm.load started.alarm
            )

        ( Events.Stopped, On _ ) ->
            ( { state
                | clock = Off
                , mobbers = Mobbers.rotate state.mobbers
              }
            , Cmd.none
            )

        _ ->
            ( state, Cmd.none )


assignRoles : Mob -> List ( Role, Mobber )
assignRoles state =
    Mobbers.assignRoles state.roles state.mobbers
