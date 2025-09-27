{- TODOs and bugs:
   Always loads whole database, this isn't sustainable obviously
   Loading future dates loads today's comic; should just fail (Or even better, not allow a load attempt)
   Not liking the UI very much, should possible pivot to
-}


port module Main exposing (..)

import Array
import Browser
import Calendar exposing (Date, fromRawParts, getDay, getMonth, getYear)
import Css exposing (..)
import Html.Styled exposing (..)
import Html.Styled.Attributes exposing (class, css, draggable, id, src, type_, value)
import Html.Styled.Events exposing (onClick, onInput, onMouseOver, onSubmit)
import Json.Decode as Decode exposing (Decoder, decodeValue, errorToString, field, list, map3, string)
import Json.Encode as Encode
import List exposing (range)
import List.Extra
import Maybe exposing (andThen, withDefault)
import Time exposing (Month(..), Weekday(..))


comicsDecoder : Decoder Comic
comicsDecoder =
    map3 Comic
        (field "date" rawDateDecoder)
        (field "image" string)
        (field "themes" (list string))


decodeComics : Decode.Value -> Result Decode.Error (List Comic)
decodeComics value =
    decodeValue (list comicsDecoder) value


rawDateDecoder : Decoder Date
rawDateDecoder =
    Decode.string
        |> Decode.andThen
            (\date ->
                let
                    parts : List String
                    parts =
                        String.split "-" date

                    maybeYear : Maybe Int
                    maybeYear =
                        List.Extra.getAt 0 parts |> andThen String.toInt

                    maybeMonthAsInt : Maybe Int
                    maybeMonthAsInt =
                        List.Extra.getAt 1 parts |> andThen String.toInt

                    maybeDay : Maybe Int
                    maybeDay =
                        List.Extra.getAt 2 parts |> andThen String.toInt

                    --  maybeMonth = (andThen (\i -> Array.get i Calendar.months) maybeMonthAsInt)
                    intToMonth : Int -> Maybe Month
                    intToMonth i =
                        Array.get (i - 1) Calendar.months
                in
                -- let _ = Debug.log "stuff" (maybeYear, andThen intToMonth maybeMonthAsInt, maybeDay) in
                -- let maybeMonth = List.Extra.getAt 1 parts |> (andThen String.toInt) |> (andThen (\i -> Array.get i Calendar.months)) in
                case ( maybeYear, andThen intToMonth maybeMonthAsInt, maybeDay ) of
                    ( Just year, Just month, Just day ) ->
                        fromRawParts { day = day, month = month, year = year } |> Maybe.map Decode.succeed |> withDefault (Decode.fail ("Date was invalid (may be an impossible date): " ++ date))

                    ( _, _, _ ) ->
                        Decode.fail ("At least one date part failed to parse: " ++ date)
            )


encodeComics : List Comic -> Encode.Value
encodeComics comics =
    Encode.list encodeComic comics


encodeComic : Comic -> Encode.Value
encodeComic comic =
    Encode.object
        [ ( "date", encodeDate comic.date )
        , ( "image", Encode.string comic.image )
        , ( "themes", Encode.list Encode.string comic.themes )
        ]


encodeDate : Calendar.Date -> Encode.Value
encodeDate date =
    Encode.string <| dateToString date


dateToString : Date -> String
dateToString date =
    String.join "-"
        [ date |> getYear |> String.fromInt
        , date |> getMonth |> Calendar.monthToInt |> String.fromInt |> String.pad 2 '0'
        , date |> getDay |> String.fromInt |> String.pad 2 '0'
        ]



-- MAIN


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view >> toUnstyled
        , subscriptions = subscriptions
        }



-- PORTS


port sendLoadComicsRequest : List String -> Cmd msg


port loadComicsReceiver : (Decode.Value -> msg) -> Sub msg


port sendSaveRequest : Encode.Value -> Cmd msg


port saveReceiver : (String -> msg) -> Sub msg


port initialDataReceiver : (Decode.Value -> msg) -> Sub msg


type alias Comic =
    { date : Date
    , image : String
    , themes : List String
    }



-- MODEL


type alias Flags =
    { startingMonthAsPosix : Int
    }


type alias Model =
    { comics : List Comic
    , notice : String
    , newTheme : String
    , curTheme : String
    , hoveredComic : Maybe Date
    , activeMonth : Date
    }


init : Flags -> ( Model, Cmd msg )
init flags =
    let
        { startingMonthAsPosix } =
            flags
    in
    ( { comics = []
      , notice = ""
      , newTheme = ""
      , curTheme = ""
      , hoveredComic = Nothing
      , activeMonth = Calendar.fromPosix (Time.millisToPosix startingMonthAsPosix)
      }
    , Cmd.none
    )



-- UPDATE


toggleInList : b -> List b -> List b
toggleInList comic selection =
    let
        toggle : List b -> List b
        toggle s =
            if List.member comic s then
                List.filter (\x -> x /= comic) s

            else
                List.append s [ comic ]
    in
    toggle selection



-- toggleSelection : Model -> Date -> Dict String (List Date)
-- toggleSelection model comic =
--     Dict.update model.curTheme
--         (toggleInList comic)
--         model.themes


addThemeToComic : Model -> Date -> List Comic
addThemeToComic model date =
    let
        theme : String
        theme =
            if String.isEmpty model.newTheme then
                model.curTheme

            else
                model.newTheme

        toggleTheme : Comic -> Comic
        toggleTheme c =
            { c
                | themes =
                    if List.member theme c.themes then
                        List.Extra.remove theme c.themes

                    else
                        theme :: c.themes
            }

        p : Comic -> Bool
        p c =
            c.date == date
    in
    List.Extra.updateIf p toggleTheme model.comics


type Msg
    = Submit
    | LoadComics (List Date)
    | RecvComicImage String
    | RecvComics (Result Decode.Error (List Comic))
    | RecvInitialData (Result Decode.Error (List Comic))
    | ClickComic Date
    | SelectTheme String
    | SetNewThemeName String
    | SetHoveredComic Date
    | PrevMonth
    | NextMonth


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        LoadComics comics ->
            ( model, comics |> List.map dateToString |> sendLoadComicsRequest )

        Submit ->
            ( model, encodeComics model.comics |> sendSaveRequest )

        RecvComicImage _ ->
            ( model, Cmd.none )

        RecvComics res ->
            case res of
                Ok new ->
                    ( { model | comics = List.concat [ new, model.comics ] }, Cmd.none )

                Err err ->
                    ( { model | notice = "failed to get comics: " ++ errorToString err }, Cmd.none )

        RecvInitialData res ->
            case res of
                Ok data ->
                    ( { model | comics = data }, Cmd.none )

                Err err ->
                    ( { model | notice = "failed to get comics: " ++ errorToString err }, Cmd.none )

        ClickComic date ->
            if List.all String.isEmpty [ model.curTheme, model.newTheme ] then
                ( model, Cmd.none )

            else if String.isEmpty model.newTheme then
                ( { model | comics = addThemeToComic model date }, Cmd.none )

            else
                ( { model | newTheme = "", comics = addThemeToComic model date }, Cmd.none )

        SelectTheme name ->
            ( { model | curTheme = name }, Cmd.none )

        SetNewThemeName name ->
            ( { model | newTheme = name, curTheme = name }, Cmd.none )

        SetHoveredComic date ->
            ( { model | hoveredComic = Just date }, Cmd.none )

        PrevMonth ->
            ( { model | activeMonth = Calendar.decrementMonth model.activeMonth }, Cmd.none )

        NextMonth ->
            ( { model | activeMonth = Calendar.incrementMonth model.activeMonth }, Cmd.none )



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ saveReceiver RecvComicImage
        , initialDataReceiver (decodeComics >> RecvInitialData)
        , loadComicsReceiver (decodeComics >> RecvComics)
        ]


comicButton : Model -> Comic -> Html Msg
comicButton model comic =
    let
        isSelected : Bool
        isSelected =
            List.member model.curTheme comic.themes
    in
    div []
        [ img
            [ onClick (ClickComic comic.date)
            , onMouseOver (SetHoveredComic comic.date)
            , draggable "false"
            , css
                [ width (Css.px 100)
                , padding (Css.px 10)
                , if isSelected then
                    border3 (px 1) solid (hex "ff0000")

                  else
                    border3 (px 1) solid (hex "000000")
                ]
            , src ("data:image/png;base64, " ++ comic.image)
            ]
            []
        ]



-- TODO: remove, dead code and I don't need anymore
-- images : Model -> Html Msg
-- images model =
--     case model.comics of
--         Nothing ->
--             div [] [ text "nothing here..." ]
--         Just data ->
--             div [ css [ displayFlex, height (Css.pct 100), flexWrap wrap, property "gap" "1em" ] ] (List.map (comicButton model) data)


themeBtn : { a | curTheme : String } -> String -> Html Msg
themeBtn model t =
    let
        bg : Style
        bg =
            if t == model.curTheme then
                backgroundColor (hex "d0d0d0")

            else
                backgroundColor (hex "FFFFFF")
    in
    button [ onClick (SelectTheme t), css [ bg ] ] [ text t ]


themeSelector : Model -> Html Msg
themeSelector model =
    let
        themes : List String
        themes =
            model.comics
                |> List.concatMap (\c -> c.themes)
                |> List.sort
    in
    div [] <| List.append [ input [ value model.newTheme, type_ "text", onInput SetNewThemeName ] [] ] (List.map (themeBtn model) <| List.Extra.unique themes)



-- VIEW


asImage : Maybe { a | image : String } -> msg -> Html msg
asImage maybeComic loader =
    case maybeComic of
        Just c ->
            img [ draggable "false", css [ maxWidth (Css.pct 100), maxHeight (Css.pct 100) ], src ("data:image/png;base64, " ++ c.image) ] []

        Nothing ->
            div [ onClick loader ] [ text "missing.." ]


monthAsString : Month -> String
monthAsString month =
    case month of
        Jan ->
            "Jan"

        Feb ->
            "Feb"

        Mar ->
            "Mar"

        Apr ->
            "Apr"

        May ->
            "May"

        Jun ->
            "Jun"

        Jul ->
            "Jul"

        Aug ->
            "Aug"

        Sep ->
            "Sep"

        Oct ->
            "Oct"

        Nov ->
            "Nov"

        Dec ->
            "Dec"


weekdayAsString : Weekday -> String
weekdayAsString weekday =
    case weekday of
        Sun ->
            "Sun"

        Mon ->
            "Mon"

        Tue ->
            "Tue"

        Wed ->
            "Wed"

        Thu ->
            "Thu"

        Fri ->
            "Fri"

        Sat ->
            "Sat"


weekdayAsOffset : Weekday -> Int
weekdayAsOffset weekday =
    case weekday of
        Mon ->
            0

        Tue ->
            1

        Wed ->
            2

        Thu ->
            3

        Fri ->
            4

        Sat ->
            5

        Sun ->
            6


dayNumeral : Maybe Date -> Bool -> Html msg
dayNumeral maybeDate isSelected =
    let
        textcol : Color
        textcol =
            if isSelected then
                hex "F00"

            else
                hex "000"

        -- TODO: refactor, at least the shitty name
        d : String
        d =
            case maybeDate of
                Just date ->
                    String.fromInt <| Calendar.getDay date

                Nothing ->
                    ""
    in
    div [ css [ position absolute, margin (Css.px 3), top (Css.px 0), left (Css.px 0), property "float" "left", color textcol ] ] [ text d ]


calendarGrid : Model -> Html Msg
calendarGrid model =
    let
        gridYear : Int
        gridYear =
            getYear model.activeMonth

        gridMonth : Month
        gridMonth =
            getMonth model.activeMonth

        weekDayOfFirstDay : Weekday
        weekDayOfFirstDay =
            case fromRawParts { day = 1, month = gridMonth, year = gridYear } of
                Just date ->
                    Calendar.getWeekday date

                Nothing ->
                    Mon

        makeDate : Int -> Maybe Date
        makeDate n =
            fromRawParts { day = n, month = gridMonth, year = gridYear }

        -- let makeDate n = String.join "-" [ "2012"
        --         , "12"
        --         , (String.fromInt n |> Str
        -- let _ = Debug.log "25th of nov 2020: " (fromRawParts <| { day = 25, month = Nov, year = 2020 }) in
        cell : Int -> Html Msg
        cell nprime =
            let
                offset : Int
                offset =
                    weekdayAsOffset weekDayOfFirstDay

                -- let offset = ((withDefault 0) <| Maybe.map (weekdayAsOffset) <| (Maybe.map Calendar.getWeekday) <| (andThen (Calendar.setDay 1) <| (makeDate nprime))) in
                n : Int
                n =
                    nprime - offset

                maybeDate : Maybe Date
                maybeDate =
                    makeDate n

                isSelected : Bool
                isSelected =
                    case andThen (getComic model) maybeDate of
                        Just comic ->
                            List.member model.curTheme comic.themes

                        Nothing ->
                            False
            in
            div
                [ css
                    [ border2 (px 1) dashed
                    , position relative
                    , displayFlex
                    , alignItems center
                    , justifyContent center
                    , if isSelected then
                        backgroundColor (hex "dfdfdf")

                      else
                        backgroundColor unset
                    , if isSelected then
                        border3 (px 2) solid (hex "ff0000")

                      else
                        border3 (px 1) solid (hex "000000")
                    ]
                , case andThen (getComic model) (makeDate n) of
                    Just comic ->
                        onClick (ClickComic comic.date)

                    -- HACK: this useless handler is silly, we should just not put any attribute
                    Nothing ->
                        onSubmit Submit
                , case andThen (getComic model) (makeDate n) of
                    Just comic ->
                        onMouseOver (SetHoveredComic comic.date)

                    -- HACK: this useless handler is silly, we should just not put any attribute
                    Nothing ->
                        onSubmit Submit
                , draggable "false"
                ]
                [ text ""

                -- TODO examine this line again
                -- , span [] [ Maybe.map Calendar.getWeekday (makeDate n) |> Maybe.map weekdayAsString |> withDefault "" |> text ]
                -- TODO: this is probably good
                -- , span [] [ text <| (withDefault "") <| (Maybe.map dateToString) <| (makeDate n)]
                , dayNumeral (makeDate n) isSelected
                , case maybeDate of
                    Just date ->
                        asImage (getComic model date) (LoadComics [ date ])

                    Nothing ->
                        span [] []
                ]
    in
    div
        [ css
            [ width (Css.pct 100)
            , property "display" "grid"
            , property "grid-template-rows" "repeat(6, 5em)"
            , property "grid-template-columns" "repeat(7, auto)"
            ]
        ]
        -- (Array.toList (Array.repeat 31 cell))
        (range 1 42 |> List.map cell)


getComic : Model -> Date -> Maybe Comic
getComic model date =
    List.Extra.find (\c -> c.date == date) model.comics


themeChips : List String -> List (Html msg)
themeChips themes =
    List.map (\t -> span [] [ text "-", text t ]) themes


preview : Model -> Html Msg
preview model =
    -- let
    --     getAsStruct hovered =
    --         List.Extra.find (\c -> c.date == hovered) (withDefault [] model.comics)
    -- in
    case model.hoveredComic |> andThen (getComic model) of
        Nothing ->
            div [ css [ height (Css.pct 100) ] ] [ text "Hover.." ]

        Just hovered ->
            div [ css [ height (Css.pct 100) ] ]
                [ img [ css [ height (Css.pct 90) ], src ("data:image/png;base64, " ++ hovered.image) ] []
                , span [ css [ displayFlex, property "gap" "5px" ] ] (text (dateToString hovered.date) :: themeChips hovered.themes)
                ]


view : Model -> Html Msg
view model =
    let
        pad : Em
        pad =
            Css.em 1
    in
    div [ class "app", id "app" ]
        [ div [ id "top", css [ displayFlex, padding pad, height (Css.vh 50) ] ]
            [ preview model
            , themeSelector model
            , button [ onClick Submit ] [ text "Save" ]
            ]
        , div [ id "bottom", css [ padding pad, height (Css.vh 50) ] ]
            -- [ images model ]
            [ div [ css [ displayFlex, property "gap" "0.5em", alignItems end ] ]
                [ button [ onClick PrevMonth ] [ text "< prev" ]
                , span [ css [ fontSize (Css.em 1.5) ] ] [ text <| String.fromInt (getYear model.activeMonth) ]
                , span [ css [ fontSize (Css.em 1.2) ] ] [ text <| monthAsString (getMonth model.activeMonth) ]
                , button [ onClick NextMonth ] [ text "prev >" ]
                ]
            , calendarGrid model
            ]
        ]



-- onEnter : msg -> Attribute msg
-- onEnter onEnterAction =
--     on "keyup" <|
--         Decode.andThen
--             (\kc ->
--                 if kc == 13 then
--                     Decode.succeed onEnterAction
--                 else
--                     Decode.fail (String.fromInt kc)
--             )
--             keyCode
