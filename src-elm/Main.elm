port module Main exposing (Flags, Model, Msg, main)

import Browser
import Color exposing (RGB(..), colorForSessionType, computeCurrentColor)
import Config exposing (Config)
import Html exposing (Html, button, div, p, text)
import Html.Attributes exposing (attribute, class, id)
import Html.Events exposing (onClick)
import I18n
import Json
    exposing
        ( ExternalMessage(..)
        , configEncoder
        , currentStateEncoder
        , elmMessageBuilder
        , elmMessageEncoder
        , externalMessageDecoder
        , soundMessageEncoder
        )
import Json.Decode as Decode
import Json.Encode as Encode
import News
import Pomodoro
import Seconds exposing (Seconds)
import SessionStatus exposing (SessionStatus(..))
import SessionType exposing (SessionType(..))
import Stats
import Themes exposing (Theme)
import TimeHelper exposing (getCurrentMaxTime)
import Types exposing (CurrentState, ResetType(..), Setting(..), SettingTab(..), SettingType(..))
import View.Drawer
import View.Nav
import View.Timer


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , subscriptions = subscriptions
        , update = update
        , view = view
        }


type alias Model =
    { appVersion : String
    , config : Config
    , currentColor : RGB
    , currentState : CurrentState
    , drawerOpen : Bool
    , error : Maybe String
    , focusLabel : String
    , longBreakLabel : String
    , pomodoroState : Maybe Pomodoro.State
    , settingTab : SettingTab
    , shortBreakLabel : String
    , statsUi : Stats.StatsUiState
    , strokeDasharray : Float
    , theme : Theme
    , themes : List Theme
    , volumeSliderHidden : Bool
    }


type alias Flags =
    { appVersion : String
    }


type alias Defaults =
    { longBreakDuration : Seconds
    , maxRoundNumber : Int
    , pomodoroDuration : Seconds
    , shortBreakDuration : Seconds
    }


defaults : Defaults
defaults =
    { longBreakDuration = 20 * 60
    , maxRoundNumber = 4
    , pomodoroDuration = 25 * 60
    , shortBreakDuration = 5 * 60
    }


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        theme =
            defaultTheme

        currentState =
            { color = theme.colors.focusRound
            , paused = False
            , percentage = 1
            , sessionStatus = NotStarted
            }
    in
    ( { appVersion = flags.appVersion
      , config =
            { alwaysOnTop = True
            , autoQuit = Nothing
            , autoStartBreakTimer = True
            , autoStartOnAppStartup = False
            , autoStartWorkTimer = True
            , defaultFocusLabel = "Foco"
            , defaultLongBreakLabel = "Pausa longa"
            , defaultShortBreakLabel = "Pausa curta"
            , desktopNotifications = True
            , focusAudio = Nothing
            , focusDuration = 1500
            , language = "pt-BR"
            , lastSeenVersion = Nothing
            , longBreakAudio = Nothing
            , longBreakDuration = 1200
            , maxRoundNumber = 4
            , maxSessionDuration = 90 * 60
            , minimizeToTray = True
            , minimizeToTrayOnClose = True
            , muted = False
            , shortBreakAudio = Nothing
            , shortBreakDuration = 300
            , startMinimized = False
            , systemStartupAutoStart = False
            , theme = "pomodorolm"
            , tickSoundsDuringBreak = True
            , tickSoundsDuringWork = True
            , volume = Just 100
            }
      , currentColor = theme.colors.focusRound
      , currentState = currentState
      , drawerOpen = False
      , error = Nothing
      , focusLabel = "Foco"
      , longBreakLabel = "Pausa longa"
      , pomodoroState = Nothing
      , settingTab = TimerTab
      , shortBreakLabel = "Pausa curta"
      , statsUi = Stats.defaultUiState
      , strokeDasharray = 691.3321533203125
      , theme = theme
      , themes = []
      , volumeSliderHidden = True
      }
    , Cmd.batch
        [ sendMessageFromElm (elmMessageBuilder "update_current_state" currentState currentStateEncoder)
        , sendMessageFromElm (elmMessageEncoder { name = "get_init_data", value = Nothing })
        , setThemeColors (Json.themeColorsEncoder theme.colors)
        ]
    )


type Msg
    = AudioFileRequested SessionType
    | ChangeSettingTab SettingTab
    | ChangeTheme Theme
    | CloseWindow
    | DismissError
    | MinimizeWindow
    | NewsBadgeClick
    | ProcessExternalMessage Decode.Value
    | Reset ResetType
    | ResetAudioFile SessionType
    | ResetSettings
    | SetVolumeBarVisibility Bool
    | SkipCurrentRound
    | StatsChangeOffset Int
    | StatsChangePeriod Stats.StatsPeriod
    | StatsDeleteEntry String
    | StatsDismissNotice
    | StatsExport String
    | StatsImport
    | StatsJumpToDayOffset Int
    | StatsSubmitAdjustment String Int
    | StatsToggleAdjustApplyToGross
    | StatsToggleAdjustOpen
    | StatsToggleSettingsOpen
    | StatsUpdateAdjustLabel String
    | StatsUpdateAdjustMinutes String
    | StatsUpdateConfig Stats.StatsConfig
    | ToggleDrawer
    | ToggleMute Bool
    | TogglePlayStatus
    | UpdateLabel SessionType String
    | UpdateSetting SettingType
    | UpdateVolume String


update : Msg -> Model -> ( Model, Cmd Msg )
update msg ({ config } as model) =
    case msg of
        AudioFileRequested sessionType ->
            ( model
            , sendMessageFromElm
                (elmMessageEncoder
                    { name = "choose_sound_file"
                    , value = Just <| SessionType.toString sessionType
                    }
                )
            )

        ChangeSettingTab settingTab ->
            let
                cmd =
                    if settingTab == StatsTab then
                        fetchStatsCmd model.statsUi

                    else
                        Cmd.none
            in
            ( { model | settingTab = settingTab }, cmd )

        ChangeTheme theme ->
            changeTheme theme model

        CloseWindow ->
            ( model
            , if model.config.minimizeToTrayOnClose then
                hideWindow ()

              else
                closeWindow ()
            )

        DismissError ->
            ( { model | error = Nothing }, Cmd.none )

        MinimizeWindow ->
            ( model
            , if model.config.minimizeToTray then
                hideWindow ()

              else
                minimizeWindow ()
            )

        NewsBadgeClick ->
            let
                updatedConfig =
                    { config | lastSeenVersion = Just model.appVersion }
            in
            ( { model | config = updatedConfig }
            , sendMessageFromElm (elmMessageBuilder "update_config" updatedConfig configEncoder)
            )

        ProcessExternalMessage externalMessage ->
            case Decode.decodeValue externalMessageDecoder externalMessage of
                Err e ->
                    ( { model | error = Just <| Decode.errorToString e }, Cmd.none )

                Ok (ErrorMsg errorMessage) ->
                    ( { model | error = Just errorMessage }, Cmd.none )

                Ok (InitDataMsg c) ->
                    processExternalInitMessage c model

                Ok (RustStateMsg pomodoroState) ->
                    processExternalRustMessage pomodoroState model

                Ok (SoundFilePath sessionType path) ->
                    let
                        ( newConfig, cmd ) =
                            processExternalSoundFilePathMessage sessionType path config
                    in
                    ( { model | config = newConfig }
                    , cmd
                    )

                Ok (StatsNoticeMsg noticeText) ->
                    let
                        ui =
                            model.statsUi
                    in
                    ( { model | statsUi = { ui | notice = Just noticeText } }
                    , Cmd.none
                    )

                Ok (StatsPayloadMsg payload maybeNotice) ->
                    let
                        ui =
                            model.statsUi
                    in
                    ( { model
                        | statsUi =
                            { ui
                                | notice =
                                    case maybeNotice of
                                        Just textMsg ->
                                            Just textMsg

                                        Nothing ->
                                            ui.notice
                                , payload = Just payload
                            }
                      }
                    , Cmd.none
                    )

        Reset resetType ->
            let
                currentState =
                    { color =
                        case model.pomodoroState of
                            Just state ->
                                colorForSessionType state.currentSession.sessionType model.theme.colors

                            Nothing ->
                                model.theme.colors.focusRound
                    , paused = model.pomodoroState |> Maybe.map (\state -> state.currentSession.status == Paused) |> Maybe.withDefault False
                    , percentage = 1
                    , sessionStatus = NotStarted
                    }
            in
            ( model
            , Cmd.batch
                [ sendMessageFromElm (elmMessageBuilder "update_current_state" currentState currentStateEncoder)
                , sendMessageFromElm
                    (elmMessageEncoder
                        { name =
                            case resetType of
                                CurrentRound ->
                                    "reset_round"

                                EntireSession ->
                                    "reset_session"
                        , value = Nothing
                        }
                    )
                ]
            )

        ResetAudioFile sessionType ->
            let
                newConfig =
                    case sessionType of
                        Focus ->
                            { config | focusAudio = Nothing }

                        LongBreak ->
                            { config | longBreakAudio = Nothing }

                        ShortBreak ->
                            { config | shortBreakAudio = Nothing }
            in
            ( { model | config = newConfig }
            , sendMessageFromElm (elmMessageBuilder "update_config" newConfig configEncoder)
            )

        ResetSettings ->
            let
                newConfig =
                    { config
                        | focusDuration = defaults.pomodoroDuration
                        , longBreakDuration = defaults.longBreakDuration
                        , maxRoundNumber = defaults.maxRoundNumber
                        , shortBreakDuration = defaults.shortBreakDuration
                    }
            in
            ( { model | config = newConfig }
            , Cmd.batch
                [ sendMessageFromElm (elmMessageEncoder { name = "reset_session", value = Nothing })
                , sendMessageFromElm (elmMessageBuilder "update_config" newConfig configEncoder)
                ]
            )

        SetVolumeBarVisibility visible ->
            ( { model | volumeSliderHidden = not visible }, Cmd.none )

        SkipCurrentRound ->
            ( model
            , sendMessageFromElm (elmMessageEncoder { name = "skip", value = Nothing })
            )

        StatsChangeOffset newOffset ->
            let
                ui =
                    model.statsUi

                updatedUi =
                    { ui | offset = min 0 newOffset }
            in
            ( { model | statsUi = updatedUi }
            , fetchStatsCmd updatedUi
            )

        StatsChangePeriod newPeriod ->
            let
                ui =
                    model.statsUi

                updatedUi =
                    { ui | offset = 0, period = newPeriod }
            in
            ( { model | statsUi = updatedUi }
            , fetchStatsCmd updatedUi
            )

        StatsDeleteEntry entryId ->
            let
                ui =
                    model.statsUi
            in
            ( model
            , sendMessageFromElm
                (elmMessageBuilder "delete_stats_entry"
                    { entryId = entryId, offset = ui.offset, period = ui.period }
                    Stats.deleteEntryEncoder
                )
            )

        StatsDismissNotice ->
            let
                ui =
                    model.statsUi
            in
            ( { model | statsUi = { ui | notice = Nothing } }
            , Cmd.none
            )

        StatsExport format ->
            ( model
            , sendMessageFromElm
                (elmMessageBuilder "export_stats" format Stats.exportStatsEncoder)
            )

        StatsImport ->
            let
                ui =
                    model.statsUi
            in
            ( model
            , sendMessageFromElm
                (elmMessageBuilder "import_stats"
                    { merge = True, offset = ui.offset, period = ui.period }
                    Stats.importStatsEncoder
                )
            )

        StatsJumpToDayOffset dayOffset ->
            let
                ui =
                    model.statsUi

                updatedUi =
                    { ui | offset = min 0 dayOffset, period = Stats.Daily }
            in
            ( { model | statsUi = updatedUi }
            , fetchStatsCmd updatedUi
            )

        StatsSubmitAdjustment studyDay deltaNetSecs ->
            let
                ui =
                    model.statsUi

                updatedUi =
                    { ui | adjustLabelInput = "", adjustOpen = False }
            in
            ( { model | statsUi = updatedUi }
            , sendMessageFromElm
                (elmMessageBuilder "add_manual_adjustment"
                    { applyToGross = ui.adjustApplyToGross
                    , deltaNetSecs = deltaNetSecs
                    , label = ui.adjustLabelInput
                    , offset = ui.offset
                    , period = ui.period
                    , studyDay = studyDay
                    }
                    Stats.manualAdjustmentEncoder
                )
            )

        StatsToggleAdjustApplyToGross ->
            let
                ui =
                    model.statsUi
            in
            ( { model | statsUi = { ui | adjustApplyToGross = not ui.adjustApplyToGross } }
            , Cmd.none
            )

        StatsToggleAdjustOpen ->
            let
                ui =
                    model.statsUi
            in
            ( { model | statsUi = { ui | adjustOpen = not ui.adjustOpen } }
            , Cmd.none
            )

        StatsToggleSettingsOpen ->
            let
                ui =
                    model.statsUi
            in
            ( { model | statsUi = { ui | settingsOpen = not ui.settingsOpen } }
            , Cmd.none
            )

        StatsUpdateAdjustLabel value ->
            let
                ui =
                    model.statsUi
            in
            ( { model | statsUi = { ui | adjustLabelInput = value } }
            , Cmd.none
            )

        StatsUpdateAdjustMinutes value ->
            let
                ui =
                    model.statsUi
            in
            ( { model | statsUi = { ui | adjustMinutesInput = value } }
            , Cmd.none
            )

        StatsUpdateConfig newStatsConfig ->
            let
                ui =
                    model.statsUi
            in
            ( model
            , sendMessageFromElm
                (elmMessageBuilder "update_stats_config"
                    { config = newStatsConfig, offset = ui.offset, period = ui.period }
                    Stats.updateStatsConfigEncoder
                )
            )

        ToggleDrawer ->
            let
                opening =
                    not model.drawerOpen

                newConfig =
                    { config
                        | focusDuration =
                            if model.config.focusDuration == 0 then
                                60

                            else
                                model.config.focusDuration
                        , longBreakDuration =
                            if model.config.longBreakDuration == 0 then
                                60

                            else
                                model.config.longBreakDuration
                        , maxRoundNumber =
                            if model.config.maxRoundNumber == 0 then
                                1

                            else
                                model.config.maxRoundNumber
                        , shortBreakDuration =
                            if model.config.shortBreakDuration == 0 then
                                60

                            else
                                model.config.shortBreakDuration
                    }

                cmd =
                    if opening && model.settingTab == StatsTab then
                        fetchStatsCmd model.statsUi

                    else
                        Cmd.none
            in
            ( { model
                | config = newConfig
                , drawerOpen = opening
              }
            , cmd
            )

        ToggleMute muted ->
            let
                newVolume =
                    if muted then
                        Just 0

                    else if (model.config.volume |> Maybe.withDefault 0) > 0 then
                        model.config.volume

                    else
                        Just 100

                newConfig =
                    { config | muted = muted, volume = newVolume }
            in
            ( { model | config = newConfig }
            , sendMessageFromElm (elmMessageBuilder "update_config" newConfig configEncoder)
            )

        TogglePlayStatus ->
            togglePlayStatus model

        UpdateLabel sessionType label ->
            case sessionType of
                Focus ->
                    ( { model | focusLabel = label }
                    , sendMessageFromElm (elmMessageEncoder { name = "set_session_label", value = Just label })
                    )

                LongBreak ->
                    ( { model | longBreakLabel = label }, Cmd.none )

                ShortBreak ->
                    ( { model | shortBreakLabel = label }, Cmd.none )

        UpdateSetting settingType ->
            let
                withNoCmd m =
                    ( m, Cmd.none )

                withReset m =
                    ( m, sendMessageFromElm (elmMessageEncoder { name = "reset_session", value = Nothing }) )

                toInt value =
                    case String.toInt value of
                        Just stringValue ->
                            stringValue

                        Nothing ->
                            0

                ( newConfig, newCmd ) =
                    case settingType of
                        AutoQuit sessionTypeString ->
                            { config | autoQuit = SessionType.fromString sessionTypeString } |> withNoCmd

                        FocusTime value ->
                            { config | focusDuration = min (config.maxSessionDuration * 60) (toInt value * 60) } |> withReset

                        Label sessionType label ->
                            (case sessionType of
                                Focus ->
                                    { config | defaultFocusLabel = label }

                                LongBreak ->
                                    { config | defaultLongBreakLabel = label }

                                ShortBreak ->
                                    { config | defaultShortBreakLabel = label }
                            )
                                |> withNoCmd

                        Language newLangStr ->
                            let
                                oldLang =
                                    I18n.fromString config.language

                                newLang =
                                    I18n.fromString newLangStr

                                newDefaultFocus =
                                    I18n.swapDefaultLabel Focus oldLang newLang config.defaultFocusLabel

                                newDefaultShort =
                                    I18n.swapDefaultLabel ShortBreak oldLang newLang config.defaultShortBreakLabel

                                newDefaultLong =
                                    I18n.swapDefaultLabel LongBreak oldLang newLang config.defaultLongBreakLabel

                                refreshCmd =
                                    if model.statsUi.payload /= Nothing then
                                        fetchStatsCmd model.statsUi

                                    else
                                        Cmd.none
                            in
                            ( { config
                                | defaultFocusLabel = newDefaultFocus
                                , defaultLongBreakLabel = newDefaultLong
                                , defaultShortBreakLabel = newDefaultShort
                                , language = I18n.toString newLang
                              }
                            , refreshCmd
                            )

                        LongBreakTime value ->
                            { config | longBreakDuration = min (config.maxSessionDuration * 60) (toInt value * 60) } |> withReset

                        MaxSessionDuration value ->
                            { config | maxSessionDuration = toInt value * 60 } |> withNoCmd

                        Rounds value ->
                            { config | maxRoundNumber = min 12 (toInt value) } |> withReset

                        SaveMaxSessionDuration ->
                            { config
                                | focusDuration = min config.focusDuration config.maxSessionDuration
                                , longBreakDuration = min config.longBreakDuration config.maxSessionDuration
                                , shortBreakDuration = min config.shortBreakDuration config.maxSessionDuration
                            }
                                |> withReset

                        ShortBreakTime value ->
                            { config | shortBreakDuration = min (config.maxSessionDuration * 60) (toInt value * 60) } |> withReset

                        Toggle value ->
                            (case value of
                                AlwaysOnTop ->
                                    { config | alwaysOnTop = not config.alwaysOnTop }

                                AutoStartBreakTimer ->
                                    { config | autoStartBreakTimer = not config.autoStartBreakTimer }

                                AutoStartOnAppStartup ->
                                    { config | autoStartOnAppStartup = not config.autoStartOnAppStartup }

                                AutoStartWorkTimer ->
                                    { config | autoStartWorkTimer = not config.autoStartWorkTimer }

                                DesktopNotifications ->
                                    { config | desktopNotifications = not config.desktopNotifications }

                                MinimizeToTray ->
                                    { config | minimizeToTray = not config.minimizeToTray }

                                MinimizeToTrayOnClose ->
                                    { config | minimizeToTrayOnClose = not config.minimizeToTrayOnClose }

                                StartMinimized ->
                                    { config | startMinimized = not config.startMinimized }

                                SystemStartupAutoStart ->
                                    { config | systemStartupAutoStart = not config.systemStartupAutoStart }

                                TickSoundsDuringBreak ->
                                    { config | tickSoundsDuringBreak = not config.tickSoundsDuringBreak }

                                TickSoundsDuringWork ->
                                    { config | tickSoundsDuringWork = not config.tickSoundsDuringWork }
                            )
                                |> withNoCmd

                labelUpdates =
                    case settingType of
                        Language newLangStr ->
                            let
                                oldLang =
                                    I18n.fromString config.language

                                newLang =
                                    I18n.fromString newLangStr

                                updatedFocus =
                                    I18n.swapDefaultLabel Focus oldLang newLang model.focusLabel

                                syncCmd =
                                    if updatedFocus /= model.focusLabel then
                                        sendMessageFromElm (elmMessageEncoder { name = "set_session_label", value = Just updatedFocus })

                                    else
                                        Cmd.none
                            in
                            { cmd = syncCmd
                            , focusLabel = updatedFocus
                            , longBreakLabel = I18n.swapDefaultLabel LongBreak oldLang newLang model.longBreakLabel
                            , shortBreakLabel = I18n.swapDefaultLabel ShortBreak oldLang newLang model.shortBreakLabel
                            }

                        _ ->
                            { cmd = Cmd.none
                            , focusLabel = model.focusLabel
                            , longBreakLabel = model.longBreakLabel
                            , shortBreakLabel = model.shortBreakLabel
                            }
            in
            ( { model
                | config = newConfig
                , focusLabel = labelUpdates.focusLabel
                , longBreakLabel = labelUpdates.longBreakLabel
                , shortBreakLabel = labelUpdates.shortBreakLabel
              }
            , Cmd.batch
                [ sendMessageFromElm (elmMessageBuilder "update_config" newConfig configEncoder)
                , newCmd
                , labelUpdates.cmd
                ]
            )

        UpdateVolume volumeStr ->
            let
                newVolume =
                    case String.toInt volumeStr of
                        Just v ->
                            Just v

                        Nothing ->
                            model.config.volume

                newConfig =
                    { config | muted = (newVolume |> Maybe.withDefault 0) <= 0, volume = newVolume }
            in
            ( { model | config = newConfig }
            , sendMessageFromElm (elmMessageBuilder "update_config" newConfig configEncoder)
            )


changeTheme : Theme -> Model -> ( Model, Cmd msg )
changeTheme theme ({ config } as model) =
    let
        currentState =
            model.currentState

        newState =
            { currentState
                | color =
                    model.pomodoroState
                        |> Maybe.map (\state -> colorForSessionType state.currentSession.sessionType theme.colors)
                        |> Maybe.withDefault theme.colors.focusRound
            }

        newConfig =
            { config
                | theme = theme.name |> String.toLower
            }
    in
    ( { model
        | config = newConfig
        , currentState = newState
        , theme = theme
      }
    , Cmd.batch
        [ setThemeColors (Json.themeColorsEncoder theme.colors)
        , sendMessageFromElm (elmMessageBuilder "update_config" newConfig configEncoder)
        , sendMessageFromElm (elmMessageBuilder "update_current_state" newState currentStateEncoder)
        ]
    )


processExternalInitMessage : Json.InitData -> Model -> ( Model, Cmd Msg )
processExternalInitMessage c model =
    let
        findTheme name =
            find (\t -> (t.name |> String.toLower) == name) c.themes

        ( modelWithTheme, cmdWithTheme ) =
            let
                ( newModel, newCmd ) =
                    { model
                        | config = c.config
                        , focusLabel = c.config.defaultFocusLabel
                        , longBreakLabel = c.config.defaultLongBreakLabel
                        , shortBreakLabel = c.config.defaultShortBreakLabel
                        , themes = c.themes
                    }
                        |> processExternalRustMessage c.pomodoroState

                -- Fall back on the default theme if the configured one doesn't exist
                -- (renamed or deleted custom theme, or "pomotroid" from old default configs)
                currentTheme =
                    findTheme c.config.theme
                        |> Maybe.withDefault
                            (findTheme (defaultTheme.name |> String.toLower)
                                |> Maybe.withDefault defaultTheme
                            )

                ( updatedModel, updatedCmd ) =
                    changeTheme currentTheme newModel
            in
            ( updatedModel, Cmd.batch [ updatedCmd, newCmd ] )
    in
    -- Auto start if config is set
    if modelWithTheme.config.autoStartOnAppStartup then
        let
            ( updatedModel, updatedCmd ) =
                togglePlayStatus modelWithTheme
        in
        ( updatedModel, Cmd.batch [ cmdWithTheme, updatedCmd ] )

    else
        ( modelWithTheme, cmdWithTheme )


processExternalRustMessage : Pomodoro.State -> Model -> ( Model, Cmd Msg )
processExternalRustMessage pomodoroState model =
    let
        t =
            I18n.translations (I18n.fromString model.config.language)

        getNotification : String -> String -> String -> Seconds -> RGB -> Notification
        getNotification title body name duration (RGB r g b) =
            let
                minutes =
                    (duration |> toFloat) / 60 |> round
            in
            { blue = b
            , body = t.notifStartMinutes minutes body
            , green = g
            , name = name
            , red = r
            , title = title
            }

        getCmds : Config -> String -> String -> String -> String -> Seconds -> RGB -> Bool -> List (Cmd Msg)
        getCmds { desktopNotifications, muted } soundName title body name duration rgb quit =
            [ if desktopNotifications then
                notify <| getNotification title body name duration rgb

              else
                Cmd.none
            , if muted then
                if quit then
                    sendMessageFromElm (elmMessageEncoder { name = "quit", value = Nothing })

                else
                    Cmd.none

              else
                sendMessageFromElm (elmMessageBuilder "play_sound" { quitAfterPlay = quit, soundId = soundName } soundMessageEncoder)
            ]

        maxTime =
            getCurrentMaxTime model.config pomodoroState.currentSession

        currentColor =
            computeCurrentColor pomodoroState.currentSession.currentTime maxTime pomodoroState.currentSession.sessionType model.theme.colors

        percent =
            if maxTime /= 0 then
                toFloat (maxTime - pomodoroState.currentSession.currentTime) / toFloat maxTime

            else
                1

        currentState =
            { color = currentColor
            , paused = pomodoroState.currentSession.status == Paused
            , percentage = percent
            , sessionStatus = pomodoroState.currentSession.status
            }

        cmds =
            model.pomodoroState
                |> Maybe.map
                    (\state ->
                        -- If we’ve changed the session type
                        if state.currentSession.sessionType /= pomodoroState.currentSession.sessionType then
                            case pomodoroState.currentSession.sessionType of
                                Focus ->
                                    getCmds
                                        model.config
                                        "audio-work"
                                        (if state.currentSession.sessionType == ShortBreak then
                                            t.notifShortBreakCompleted

                                         else
                                            t.notifLongBreakCompleted
                                        )
                                        t.notifStartFocusBody
                                        "start_focus"
                                        model.config.focusDuration
                                        currentColor
                                        ((model.config.autoQuit == Just ShortBreak && state.currentSession.sessionType == ShortBreak)
                                            || (model.config.autoQuit == Just LongBreak && state.currentSession.sessionType == LongBreak)
                                        )

                                LongBreak ->
                                    getCmds
                                        model.config
                                        "audio-long-break"
                                        t.notifFocusCompleted
                                        t.notifLongBreakBody
                                        "start_long_break"
                                        model.config.longBreakDuration
                                        currentColor
                                        False

                                ShortBreak ->
                                    getCmds
                                        model.config
                                        "audio-short-break"
                                        t.notifFocusCompleted
                                        t.notifShortBreakBody
                                        "start_short_break"
                                        model.config.shortBreakDuration
                                        currentColor
                                        (model.config.autoQuit == Just Focus)

                        else
                            []
                    )
                |> Maybe.withDefault []
        ui =
            model.statsUi

        shouldPollStats =
            model.drawerOpen
                && model.settingTab
                == StatsTab
                && (pomodoroState.currentSession.status == Running || pomodoroState.currentSession.status == Paused)

        nextTickCounter =
            if shouldPollStats then
                ui.tickCounter + 1

            else
                0

        updatedStatsUi =
            { ui
                | tickCounter =
                    if nextTickCounter >= 5 then
                        0

                    else
                        nextTickCounter
            }

        statsPollCmd =
            if shouldPollStats && nextTickCounter >= 5 then
                [ fetchStatsCmd updatedStatsUi ]

            else
                []
    in
    ( { model
        | currentColor = currentColor
        , currentState = currentState
        , pomodoroState = Just pomodoroState
        , statsUi = updatedStatsUi
      }
    , Cmd.batch
        (sendMessageFromElm (elmMessageBuilder "update_current_state" currentState currentStateEncoder) :: (statsPollCmd ++ cmds))
    )


fetchStatsCmd : Stats.StatsUiState -> Cmd Msg
fetchStatsCmd ui =
    sendMessageFromElm
        (elmMessageBuilder "get_stats_view"
            { offset = ui.offset, period = ui.period }
            Stats.getStatsViewEncoder
        )


processExternalSoundFilePathMessage : SessionType -> String -> Config -> ( Config, Cmd msg )
processExternalSoundFilePathMessage sessionType path config =
    let
        newConfig =
            case sessionType of
                Focus ->
                    { config | focusAudio = Just path }

                LongBreak ->
                    { config | longBreakAudio = Just path }

                ShortBreak ->
                    { config | shortBreakAudio = Just path }
    in
    ( newConfig
    , sendMessageFromElm (elmMessageBuilder "update_config" newConfig configEncoder)
    )


togglePlayStatus : Model -> ( Model, Cmd Msg )
togglePlayStatus model =
    model.pomodoroState
        |> Maybe.map
            (\state ->
                case state.currentSession.status of
                    Running ->
                        let
                            maxTime =
                                getCurrentMaxTime model.config state.currentSession

                            currentState =
                                { color =
                                    computeCurrentColor state.currentSession.currentTime
                                        (getCurrentMaxTime model.config state.currentSession)
                                        state.currentSession.sessionType
                                        model.theme.colors
                                , paused = True
                                , percentage =
                                    if maxTime /= 0 then
                                        toFloat (maxTime - state.currentSession.currentTime) / toFloat maxTime

                                    else
                                        1
                                , sessionStatus = Paused
                                }
                        in
                        ( { model | currentState = currentState }
                        , Cmd.batch
                            [ sendMessageFromElm (elmMessageBuilder "update_current_state" currentState currentStateEncoder)
                            , sendMessageFromElm (elmMessageEncoder { name = "pause", value = Nothing })
                            ]
                        )

                    status ->
                        let
                            maxTime =
                                getCurrentMaxTime model.config state.currentSession

                            currentState =
                                { color =
                                    computeCurrentColor state.currentSession.currentTime
                                        (getCurrentMaxTime model.config state.currentSession)
                                        state.currentSession.sessionType
                                        model.theme.colors
                                , paused = False
                                , percentage =
                                    if maxTime /= 0 then
                                        toFloat (maxTime - state.currentSession.currentTime) / toFloat maxTime

                                    else
                                        1
                                , sessionStatus = status
                                }
                        in
                        ( { model | currentState = currentState }
                        , Cmd.batch
                            [ sendMessageFromElm (elmMessageBuilder "update_current_state" currentState currentStateEncoder)
                            , sendMessageFromElm (elmMessageEncoder { name = "play", value = Nothing })
                            ]
                        )
            )
        |> Maybe.withDefault ( model, Cmd.none )


find : (a -> Bool) -> List a -> Maybe a
find predicate list =
    case list of
        [] ->
            Nothing

        x :: xs ->
            if predicate x then
                Just x

            else
                find predicate xs


errorView : Maybe String -> Html Msg
errorView maybeError =
    case maybeError of
        Just message ->
            div [ class "error-banner", attribute "role" "alert" ]
                [ p [ class "error-banner__message" ] [ text message ]
                , button [ class "error-banner__close", onClick DismissError ] [ text "×" ]
                ]

        Nothing ->
            text ""


view : Model -> Html Msg
view model =
    let
        showNewsBadge =
            News.shouldShowBadge
                { appVersion = model.appVersion
                , lastSeenVersion = model.config.lastSeenVersion
                , sessionStatus = model.pomodoroState |> Maybe.map (\p -> p.currentSession.status)
                }

        t =
            I18n.translations (I18n.fromString model.config.language)
    in
    div [ id "app" ]
        [ View.Nav.navView
            { drawerOpen = model.drawerOpen
            , newsUrl = "https://concentre.org/news/" ++ model.appVersion ++ "/"
            , onDrawerToggle = ToggleDrawer
            , onNewsBadgeClick = NewsBadgeClick
            , onWindowClose = CloseWindow
            , onWindowMinimize = MinimizeWindow
            , showNewsBadge = showNewsBadge
            , t = t
            }
        , if model.drawerOpen then
            View.Drawer.view
                { onAudioFileRequested = AudioFileRequested
                , onAudioFileReset = ResetAudioFile
                , onChangeSettingTab = ChangeSettingTab
                , onSettingUpdate = UpdateSetting
                , onSettingsReset = ResetSettings
                , onThemeChange = ChangeTheme
                , statsHandlers =
                    { onChangeOffset = StatsChangeOffset
                    , onChangePeriod = StatsChangePeriod
                    , onDeleteEntry = StatsDeleteEntry
                    , onDismissNotice = StatsDismissNotice
                    , onExport = StatsExport
                    , onImport = StatsImport
                    , onJumpToDayOffset = StatsJumpToDayOffset
                    , onSubmitAdjustment = StatsSubmitAdjustment
                    , onToggleAdjustApplyToGross = StatsToggleAdjustApplyToGross
                    , onToggleAdjustOpen = StatsToggleAdjustOpen
                    , onToggleSettingsOpen = StatsToggleSettingsOpen
                    , onUpdateAdjustLabel = StatsUpdateAdjustLabel
                    , onUpdateAdjustMinutes = StatsUpdateAdjustMinutes
                    , onUpdateStatsConfig = StatsUpdateConfig
                    }
                }
                model

          else
            View.Timer.view
                { onCurrentRoundSkip = SkipCurrentRound
                , onReset = Reset
                , onSetVolumeBarVisibility = SetVolumeBarVisibility
                , onToggleMute = ToggleMute
                , onTogglePlayStatus = TogglePlayStatus
                , onUpdateLabel = UpdateLabel
                , onVolumeUpdate = UpdateVolume
                }
                t
                model
        , errorView model.error
        ]


{-| The name is kept from the Pomodorolm era: user configs store the
selected theme by its lowercased name ("pomodorolm").
-}
defaultTheme : Theme
defaultTheme =
    { colors =
        { accent = Color.fromCSSHex "#05ec8c"
        , background = Color.fromCSSHex "#2f384b"
        , backgroundLight = Color.fromCSSHex "#3d4457"
        , backgroundLightest = Color.fromCSSHex "#9ca5b5"
        , focusRound = Color.fromCSSHex "#05ec8c"
        , focusRoundEnd = Color.fromCSSHex "#ff4e4d"
        , focusRoundMiddle = Color.fromCSSHex "#ff7f0e"
        , foreground = Color.fromCSSHex "#f6f2eb"
        , foregroundDarker = Color.fromCSSHex "#c0c9da"
        , foregroundDarkest = Color.fromCSSHex "#dbe1ef"
        , longRound = Color.fromCSSHex "#0bbddb"
        , shortRound = Color.fromCSSHex "#ff4e4d"
        }
    , name = "Pomodorolm"
    }



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions _ =
    Sub.batch
        [ togglePlay (always TogglePlayStatus)
        , skip (always SkipCurrentRound)
        , sendMessageToElm ProcessExternalMessage
        ]


port togglePlay : (() -> msg) -> Sub msg


port skip : (() -> msg) -> Sub msg


port sendMessageToElm : (Decode.Value -> msg) -> Sub msg



-- PORTS


port sendMessageFromElm : Encode.Value -> Cmd msg


port closeWindow : () -> Cmd msg


port minimizeWindow : () -> Cmd msg


port hideWindow : () -> Cmd msg


type alias Notification =
    { blue : Int, body : String, green : Int, name : String, red : Int, title : String }


port notify : Notification -> Cmd msg


port setThemeColors : Encode.Value -> Cmd msg
