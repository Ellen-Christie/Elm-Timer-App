module Main exposing (..)
import Browser
import Task
import Time
import Html.Events exposing (onClick, onInput)
import Html exposing (..)
import Html.Attributes exposing (..)
-- Misc. Auxiliary functions

applyOnFirstElementSatisfies: (a -> a) -> (a -> Bool) -> List a -> List a
applyOnFirstElementSatisfies func predicate list =
    case list of
        [] ->
            []
        first :: rest ->
            if predicate first
            then
                func first :: rest
            else
                first :: applyOnFirstElementSatisfies func predicate rest

-- MAIN


main =
    Browser.element
        { init = init
        , view = view
        , update = update
        , subscriptions = subscriptions
        }



-- MODEL

type alias Clock =
    { id : ID
    , startTime : Int
    , currentTime : Int
    , paused : Bool
    , name : String}

type ClockMsg
    = Pause
    | Reset
    | TickClock
    | Rename String
    | UpdateStartTime (Maybe Int)

clockUpdate : ClockMsg -> Clock -> Clock
clockUpdate clockmsg clock =
    case clockmsg of
        Pause ->
            {clock | paused = not clock.paused}
        TickClock ->
            if clock.currentTime > 0 && clock.paused == False
                then {clock | currentTime = clock.currentTime - 1}
                else if not (clock.currentTime > 0)
                then {clock | paused = True,
                              currentTime = clock.startTime}
                else
                    clock
        Reset ->
            {clock | paused = True,
                     currentTime = clock.startTime}
        Rename newName ->
            {clock | name = newName}
        UpdateStartTime (Just newTime) ->
            {clock | startTime = newTime}
        UpdateStartTime Nothing ->
            clock

type alias ID = Int
type alias Model =
  { currentIDCount: Int
  , clockList: List Clock}


init : () -> (Model, Cmd Msg)
init _ =
  ( Model 1 [Clock 0 1000 1000 True "clocky"]
  , Cmd.none
  )



-- UPDATE

type Msg
 = Tick Time.Posix
 | MsgToClock ClockMsg ID
 | DeleteClock ID
 | NewClock



update : Msg -> Model -> (Model, Cmd Msg)
update msg model =
    case msg of
        Tick _ ->
            ( { model | clockList = List.map (clockUpdate TickClock) model.clockList}
              , Cmd.none
            )
        MsgToClock clockmsg id ->
            ( {model | clockList = applyOnFirstElementSatisfies (clockUpdate clockmsg) (\x -> x.id == id) model.clockList}
              , Cmd.none
            )
        DeleteClock id ->
            ( {model | clockList = List.filter (\x -> x.id /= id) model.clockList}
              , Cmd.none
            )
        NewClock ->
            ( {model | currentIDCount = model.currentIDCount + 1,
                       clockList = Clock model.currentIDCount 60 60 True "" :: model.clockList}
              , Cmd.none
            )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Time.every 1000 Tick

-- VIEW

view : Model -> Html Msg
view model =
    let
        renderClock : Clock -> Html Msg
        renderClock clock =
            {-let
                secondsToHours : Int -> Int
                secondsToHours seconds =
                    seconds // (60*60)

                secondsToRemainingMinutes : Int -> Int
                secondsToRemainingMinutes seconds =
                    (modBy seconds (60 * 60)) // 60

                remainingSeconds : Int -> Int
                remainingSeconds seconds =
                    modBy seconds 60

                formatTime : Int -> String
                formatTime seconds = String.fromInt (secondsToHours seconds) ++ ":" ++
                                    String.fromInt (secondsToRemainingMinutes seconds) ++ ":" ++
                                    String.fromInt (remainingSeconds seconds)
            in-}

            div [class "clock-box"]
                [div [class "click-to-edit"]
                     [input [type_ "checkbox", id ("toggle-edit-" ++ String.fromInt clock.id), class "toggle-trigger"] []
                     , label [for ("toggle-edit-" ++ String.fromInt clock.id), class "text-view"] [text clock.name]
                , input [type_ "text", class "input-view", value clock.name, onInput (\x -> MsgToClock (Rename x) clock.id)] []]
                , div [class "click-to-edit"]
                      [input [type_ "checkbox", id ("toggle-clock-edit-" ++ String.fromInt clock.id), class "toggle-trigger"] []
                      , label [for ("toggle-clock-edit-" ++ String.fromInt clock.id), class "text-view"]  [text (String.fromInt clock.currentTime)]
                , input [type_ "text", class "input-view", value (String.fromInt clock.startTime), onInput (\x -> MsgToClock (UpdateStartTime (String.toInt x)) clock.id)] []]
                , div [class "buttons-container"]
                [button [onClick (MsgToClock Pause clock.id)] [text "Pause/Unpause"]
                , button [onClick (MsgToClock Reset clock.id)] [text "Reset Timer"]
                , button [onClick (DeleteClock clock.id)] [text "Delete timer"]]
                ]
    in
    div [class "clock-list"]
    ((List.map renderClock model.clockList)
    ++ [button [onClick (NewClock)] [text "New clock"]])
