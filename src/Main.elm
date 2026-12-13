port module Main exposing (main)

import Browser
import Browser.Navigation
import Html exposing (Html)
import Html.Attributes
import Html.Events
import Process
import Task
import Url
import Url.Builder
import Url.Parser
import Url.Parser.Query
import Utils.FormatCurrency


main : Program () Model Msg
main =
    Browser.application
        { init = init
        , view =
            \model ->
                { title = "Ränta på ränta"
                , body = view model
                }
        , update = update
        , subscriptions = \_ -> Sub.none
        , onUrlRequest = UrlRequested
        , onUrlChange = UrlChanged
        }


type alias Query =
    { monthlySavings : Maybe Int
    , years : Maybe Int
    , interest : Maybe String
    , start : Maybe Int
    , savingsIncrease : Maybe String
    }


type Field
    = Years
    | Interest
    | MonthlySaving
    | Start
    | SavingsIncrease


fieldId : Field -> String
fieldId field =
    case field of
        Years ->
            "years"

        Interest ->
            "interest"

        MonthlySaving ->
            "monthly-savings"

        Start ->
            "start"

        SavingsIncrease ->
            "savings-increase"


fieldTitle : Field -> String
fieldTitle field =
    case field of
        Interest ->
            "Ränta per år (%)"

        MonthlySaving ->
            "Månadssparande"

        Start ->
            "Startbelopp"

        Years ->
            "Antal år"

        SavingsIncrease ->
            "Ökning av sparande (%)"


fieldUpdate : Field -> (String -> Msg)
fieldUpdate field =
    case field of
        Years ->
            UpdateYears

        Interest ->
            UpdateInterest

        MonthlySaving ->
            UpdateMonthlySavings

        Start ->
            UpdateStartbelopp

        SavingsIncrease ->
            UpdateSavingsIncrease


toQueryParam : Field -> String
toQueryParam f =
    case f of
        Years ->
            "years"

        Interest ->
            "interest"

        MonthlySaving ->
            "monthlySavings"

        Start ->
            "start"

        SavingsIncrease ->
            "increase"


parseSharedUrl : Url.Parser.Parser (Query -> a) a
parseSharedUrl =
    Url.Parser.query
        (Url.Parser.Query.map5
            Query
            (Url.Parser.Query.int (toQueryParam MonthlySaving))
            (Url.Parser.Query.int (toQueryParam Years))
            (Url.Parser.Query.string (toQueryParam Interest))
            (Url.Parser.Query.int (toQueryParam Start))
            (Url.Parser.Query.string (toQueryParam SavingsIncrease))
        )


shareUrl : Settings -> String
shareUrl { interest, monthlySavings, start, years, savingsIncrease } =
    Url.Builder.toQuery
        [ Url.Builder.string (toQueryParam Interest) (String.fromFloat interest)
        , Url.Builder.int (toQueryParam MonthlySaving) monthlySavings
        , Url.Builder.int (toQueryParam Start) start
        , Url.Builder.int (toQueryParam Years) years
        , Url.Builder.string (toQueryParam SavingsIncrease) (String.fromFloat savingsIncrease)
        ]


type alias Percentage =
    Float


type alias Settings =
    { interest : Percentage
    , monthlySavings : Int
    , start : Int
    , years : Int
    , savingsIncrease : Percentage
    }


type alias Model =
    { key : Browser.Navigation.Key
    , url : Url.Url
    , currentSettings : Settings
    , initialSettings : Settings
    , currentlyFocused : Maybe ( Field, String )
    }


defaultSettings : Settings
defaultSettings =
    { interest = 7.0
    , monthlySavings = 1000
    , start = 10000
    , years = 20
    , savingsIncrease = 0.0
    }


getSettingsFromQuery : Url.Url -> Settings
getSettingsFromQuery url =
    let
        maybeSettings =
            {- Clear path so parser run regardless of which path it is on -}
            { url | path = "" }
                |> Url.Parser.parse parseSharedUrl
    in
    case maybeSettings of
        Just settings ->
            Settings
                (settings.interest |> Maybe.andThen String.toFloat |> Maybe.withDefault defaultSettings.interest)
                (settings.monthlySavings |> Maybe.withDefault defaultSettings.monthlySavings)
                (settings.start |> Maybe.withDefault defaultSettings.start)
                (settings.years |> Maybe.withDefault defaultSettings.years)
                (settings.savingsIncrease |> Maybe.andThen String.toFloat |> Maybe.withDefault defaultSettings.savingsIncrease)

        Nothing ->
            defaultSettings


init : flags -> Url.Url -> Browser.Navigation.Key -> ( Model, Cmd Msg )
init _ url key =
    let
        settings =
            getSettingsFromQuery url
    in
    ( { url = url
      , key = key
      , currentSettings = settings
      , initialSettings = settings
      , currentlyFocused = Nothing
      }
    , Cmd.none
    )


port shareSettings : String -> Cmd msg


type Msg
    = UrlRequested Browser.UrlRequest
    | UrlChanged Url.Url
      -- Sliders
    | UpdateInterest String
    | UpdateMonthlySavings String
    | UpdateStartbelopp String
    | UpdateYears String
    | UpdateSavingsIncrease String
      -- Text input
    | FocusField Field
    | ApplyDraft
    | UpdateDraft String
      -- Action buttons
    | Share
    | Reset
    | DebounceQueryStringUpdate Settings


{-| Replace decimal separator with valid for String.toFloat
-}
internationalToFloat : String -> Maybe Float
internationalToFloat =
    String.replace "," "." >> String.toFloat


toFloatWithDefault : Float -> String -> Float
toFloatWithDefault default =
    internationalToFloat >> Maybe.withDefault default


debounce : Float -> Msg -> Cmd Msg
debounce ms msg =
    Process.sleep ms
        |> Task.perform (\_ -> msg)


debounceQueryStringUpdate : Settings -> Cmd Msg
debounceQueryStringUpdate settings =
    debounce 500 (DebounceQueryStringUpdate settings)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        noUpdate : ( Model, Cmd Msg )
        noUpdate =
            ( model, Cmd.none )

        settings =
            model.currentSettings
    in
    case msg of
        UpdateInterest interest ->
            case String.toFloat interest of
                Just i ->
                    let
                        updated =
                            { settings | interest = i }
                    in
                    ( { model | currentSettings = updated }, debounceQueryStringUpdate updated )

                Nothing ->
                    noUpdate

        UpdateMonthlySavings savings ->
            case String.toInt savings of
                Just s ->
                    let
                        updated =
                            { settings | monthlySavings = s }
                    in
                    ( { model | currentSettings = updated }, debounceQueryStringUpdate updated )

                Nothing ->
                    noUpdate

        UpdateStartbelopp starting ->
            case starting |> String.toInt |> Maybe.map (\s -> { settings | start = s }) of
                Just updated ->
                    ( { model | currentSettings = updated }, debounceQueryStringUpdate updated )

                Nothing ->
                    noUpdate

        UpdateYears years ->
            case String.toInt years of
                Just y ->
                    let
                        updated =
                            { settings | years = y }
                    in
                    ( { model | currentSettings = updated }, debounceQueryStringUpdate updated )

                Nothing ->
                    noUpdate

        UpdateSavingsIncrease increase ->
            case String.toFloat increase of
                Just i ->
                    let
                        updated =
                            { settings | savingsIncrease = i }
                    in
                    ( { model | currentSettings = updated }, debounceQueryStringUpdate updated )

                Nothing ->
                    noUpdate

        UrlRequested urlRequest ->
            case urlRequest of
                Browser.Internal url ->
                    ( model, Browser.Navigation.replaceUrl model.key (Url.toString url) )

                Browser.External href ->
                    ( model, Browser.Navigation.load href )

        UrlChanged url ->
            ( { model | url = url, currentSettings = getSettingsFromQuery url }
            , Cmd.none
            )

        Share ->
            let
                queryParams =
                    shareUrl model.currentSettings
            in
            ( model
            , Cmd.batch
                [ Browser.Navigation.replaceUrl model.key queryParams
                , shareSettings queryParams
                ]
            )

        Reset ->
            ( { model | currentSettings = model.initialSettings }, debounceQueryStringUpdate model.initialSettings )

        FocusField field ->
            let
                valueStr =
                    case field of
                        Interest ->
                            String.fromFloat settings.interest

                        MonthlySaving ->
                            String.fromInt settings.monthlySavings

                        Years ->
                            String.fromInt settings.years

                        Start ->
                            String.fromInt settings.start

                        SavingsIncrease ->
                            String.fromFloat settings.savingsIncrease
            in
            ( { model | currentlyFocused = Just ( field, valueStr ) }, Cmd.none )

        ApplyDraft ->
            let
                updatedSettings : Settings
                updatedSettings =
                    case model.currentlyFocused of
                        Just ( MonthlySaving, draft ) ->
                            { settings | monthlySavings = draft |> String.toInt |> Maybe.withDefault settings.monthlySavings }

                        Just ( Interest, draft ) ->
                            { settings
                                | interest =
                                    draft
                                        |> toFloatWithDefault settings.interest
                            }

                        Just ( Start, draft ) ->
                            { settings | start = draft |> String.toInt |> Maybe.withDefault settings.start }

                        Just ( Years, draft ) ->
                            { settings | years = draft |> String.toInt |> Maybe.withDefault settings.years }

                        Just ( SavingsIncrease, draft ) ->
                            { settings
                                | savingsIncrease =
                                    draft
                                        |> toFloatWithDefault settings.savingsIncrease
                            }

                        Nothing ->
                            settings
            in
            ( { model
                | currentlyFocused = Nothing
                , currentSettings = updatedSettings
              }
            , debounceQueryStringUpdate updatedSettings
            )

        UpdateDraft str ->
            let
                updated =
                    model.currentlyFocused |> Maybe.map (Tuple.mapSecond (\_ -> str))
            in
            ( { model | currentlyFocused = updated }, Cmd.none )

        DebounceQueryStringUpdate updatedSettings ->
            if updatedSettings == settings then
                ( model, Browser.Navigation.replaceUrl model.key (shareUrl settings) )

            else
                ( model, Cmd.none )


numericTextInput : Field -> List (Html.Attribute Msg) -> List (Html Msg) -> Html Msg
numericTextInput field attr =
    Html.input
        ([ Html.Attributes.type_ "text"
         , Html.Attributes.pattern "[0-9]*"
         , Html.Attributes.attribute "inputmode" "numeric"
         , Html.Events.onFocus (FocusField field)
         , Html.Events.onInput UpdateDraft
         , Html.Events.onBlur ApplyDraft
         ]
            ++ attr
        )


decimalTextInput : Field -> List (Html.Attribute Msg) -> List (Html Msg) -> Html Msg
decimalTextInput field attr =
    numericTextInput field
        (Html.Attributes.attribute "inputmode" "decimal" :: attr)


markedSlider : Field -> (number -> String) -> List (Html.Attribute Msg) -> number -> number -> List (Html Msg)
markedSlider field toString attrs current initial =
    let
        title =
            fieldTitle field

        id =
            fieldId field

        onChange =
            fieldUpdate field
    in
    [ Html.label [ Html.Attributes.for id ] [ Html.text title ]
    , Html.input
        (attrs
            ++ [ Html.Attributes.type_ "range"
               , Html.Attributes.tabindex -1
               , Html.Attributes.value (toString current)
               , Html.Attributes.list (id ++ "-marker")
               , Html.Events.onInput onChange
               ]
        )
        []
    , Html.datalist [ Html.Attributes.id (id ++ "-marker") ]
        [ Html.option [ Html.Attributes.value <| toString initial ] []
        ]
    ]


decimalInputWithSlider : Maybe ( Field, String ) -> Field -> List (Html.Attribute Msg) -> Float -> Float -> List (Html Msg)
decimalInputWithSlider currentlyFocused field attrs current initial =
    markedSlider field String.fromFloat attrs current initial
        ++ [ decimalTextInput
                field
                [ Html.Attributes.value
                    (case currentlyFocused of
                        Just ( f, draft ) ->
                            if f == field then
                                draft

                            else
                                String.fromFloat current

                        _ ->
                            String.fromFloat current
                    )
                ]
                []
           ]


numericInputWithSlider : Maybe ( Field, String ) -> Field -> List (Html.Attribute Msg) -> Int -> Int -> List (Html Msg)
numericInputWithSlider currentlyFocused field attrs current initial =
    markedSlider field String.fromInt attrs current initial
        ++ [ numericTextInput
                field
                [ Html.Attributes.value
                    (case currentlyFocused of
                        Just ( f, draft ) ->
                            if f == field then
                                draft

                            else
                                String.fromInt current

                        _ ->
                            String.fromInt current
                    )
                ]
                []
           ]


view : Model -> List (Html Msg)
view { initialSettings, currentSettings, currentlyFocused } =
    let
        decimalInput =
            decimalInputWithSlider currentlyFocused

        numericInput =
            numericInputWithSlider currentlyFocused
    in
    [ Html.section []
        [ Html.h1 [] [ Html.text "Ränta på ränta" ]
        , Html.form []
            [ Html.div []
                (decimalInput
                    Interest
                    [ Html.Attributes.min "0"
                    , Html.Attributes.max <| String.fromInt <| max 25 initialSettings.years
                    , Html.Attributes.step "0.1"
                    ]
                    currentSettings.interest
                    initialSettings.interest
                )
            , Html.div []
                (numericInput
                    MonthlySaving
                    [ Html.Attributes.min "0"
                    , Html.Attributes.max <| String.fromInt <| max 20000 initialSettings.monthlySavings
                    , Html.Attributes.step "100"
                    ]
                    currentSettings.monthlySavings
                    initialSettings.monthlySavings
                )
            , Html.div []
                (numericInput
                    Start
                    [ Html.Attributes.min "0"
                    , Html.Attributes.max <| String.fromInt <| max 1000000 initialSettings.start
                    , Html.Attributes.step "1000"
                    ]
                    currentSettings.start
                    initialSettings.start
                )
            , Html.div []
                (numericInput
                    Years
                    [ Html.Attributes.min "0"
                    , Html.Attributes.max <| String.fromInt <| max 40 initialSettings.years
                    , Html.Attributes.step "1"
                    ]
                    currentSettings.years
                    initialSettings.years
                )
            , Html.div []
                (decimalInput
                    SavingsIncrease
                    [ Html.Attributes.min "0"
                    , Html.Attributes.max <| String.fromFloat <| max 100 initialSettings.savingsIncrease
                    , Html.Attributes.step "0.1"
                    ]
                    currentSettings.savingsIncrease
                    initialSettings.savingsIncrease
                )
            ]
        , Html.div [ Html.Attributes.id "actions" ]
            [ Html.button
                [ Html.Events.onClick Share ]
                [ Html.text "Dela!" ]
            , Html.button
                [ Html.Events.onClick Reset, Html.Attributes.disabled (initialSettings == currentSettings) ]
                [ Html.text "Återställ!" ]
            ]
        ]
    , Html.div [ Html.Attributes.id "results" ]
        [ Html.table []
            [ Html.thead []
                [ Html.tr []
                    (List.map
                        (\c -> Html.th [] [ Html.text c ])
                        [ "År"
                        , "Startvärde"
                        , "Sparande"
                        , "Avkastning"
                        , "Värde vid årets slut"
                        , "Sparande (ack.)"
                        , "Avkastning (ack.)"
                        ]
                    )
                ]
            , Html.tbody []
                (List.map2
                    mapRow
                    (calculate currentSettings)
                    (calculate { initialSettings | years = currentSettings.years })
                )
            ]
        ]
    ]


mapRow : Row -> Row -> Html msg
mapRow current initial =
    Html.tr []
        (List.map
            (\v -> Html.td [] [ v ])
            [ Html.text <| String.fromInt current.year
            , formatRow current.start initial.start
            , formatRow current.yearlySavings initial.yearlySavings
            , formatRow current.yield initial.yield
            , formatRow current.valueAtYearsEnd initial.valueAtYearsEnd
            , formatRow current.yearlySavingsAccumulated initial.yearlySavingsAccumulated
            , formatRow current.yieldAccumulated initial.yieldAccumulated
            ]
        )


formatRow : Float -> Float -> Html msg
formatRow current initial =
    if current == initial then
        Html.text <| Utils.FormatCurrency.formatCurrency (round current)

    else
        let
            difference =
                current - initial

            sign =
                if difference > 0 then
                    "+"

                else
                    "-"

            color =
                if difference > 0 then
                    "green"

                else
                    "red"
        in
        Html.p []
            [ Html.text <| Utils.FormatCurrency.formatCurrency (round current)
            , Html.text " "
            , Html.span [ Html.Attributes.style "color" color ]
                [ Html.text <|
                    "("
                        ++ sign
                        ++ Utils.FormatCurrency.formatCurrency (round (abs difference))
                        ++ ")"
                ]
            ]


type alias Row =
    { year : Int
    , start : Float
    , yearlySavings : Float
    , yield : Float
    , valueAtYearsEnd : Float
    , yearlySavingsAccumulated : Float
    , yieldAccumulated : Float
    }


calculate : Settings -> List Row
calculate { monthlySavings, start, interest, years, savingsIncrease } =
    let
        initialYearlySavings : Int
        initialYearlySavings =
            monthlySavings * 12

        initialYield : Float
        initialYield =
            toFloat (start + initialYearlySavings) * (interest / 100)

        initial : Row
        initial =
            { year = 1
            , start = toFloat start
            , yearlySavings = toFloat initialYearlySavings
            , yield = initialYield
            , valueAtYearsEnd = toFloat start + toFloat initialYearlySavings + initialYield
            , yearlySavingsAccumulated = toFloat initialYearlySavings
            , yieldAccumulated = initialYield
            }
    in
    List.foldl
        (\i ->
            \acc ->
                case acc of
                    previous :: _ ->
                        let
                            yearlySavings =
                                previous.yearlySavings + previous.yearlySavings * (savingsIncrease / 100)

                            yield =
                                (previous.valueAtYearsEnd + yearlySavings) * (interest / 100.0)

                            current : Row
                            current =
                                { year = i
                                , start = previous.valueAtYearsEnd
                                , yearlySavings = yearlySavings
                                , yield = yield
                                , valueAtYearsEnd = previous.valueAtYearsEnd + yearlySavings + yield
                                , yearlySavingsAccumulated = previous.yearlySavingsAccumulated + yearlySavings
                                , yieldAccumulated = previous.yieldAccumulated + yield
                                }
                        in
                        current :: acc

                    {- We should always have at least one element, so this can never happen -}
                    [] ->
                        acc
        )
        [ initial ]
        (List.range 2 years)
        |> List.reverse
