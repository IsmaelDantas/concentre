module View.Stats exposing (EventHandlers, view)

import Html exposing (Html, button, div, input, label, option, p, select, span, text)
import Html.Attributes exposing (checked, class, disabled, id, placeholder, selected, style, title, type_, value)
import Html.Events exposing (onClick, onInput)
import Stats
    exposing
        ( DailyEntry
        , DailyStatsView
        , LabelSummary
        , MonthDayCell
        , MonthlyStatsView
        , StatsConfig
        , StatsPeriod(..)
        , StatsUiState
        , WeekDayPoint
        , WeeklyStatsView
        , entryKindToString
        , formatDuration
        , formatEfficiency
        , formatHour
        , formatSignedDuration
        )
import Svg
import Svg.Attributes as SvgAttr


type alias EventHandlers msg =
    { onChangeOffset : Int -> msg
    , onChangePeriod : StatsPeriod -> msg
    , onDeleteEntry : String -> msg
    , onDismissNotice : msg
    , onExport : String -> msg
    , onImport : msg
    , onJumpToDayOffset : Int -> msg
    , onSubmitAdjustment : String -> Int -> msg
    , onToggleAdjustApplyToGross : msg
    , onToggleAdjustOpen : msg
    , onToggleSettingsOpen : msg
    , onUpdateAdjustLabel : String -> msg
    , onUpdateAdjustMinutes : String -> msg
    , onUpdateStatsConfig : StatsConfig -> msg
    }


view : EventHandlers msg -> StatsUiState -> Html msg
view handlers ui =
    let
        periodLabel =
            case ( ui.period, ui.payload ) of
                ( Daily, Just payload ) ->
                    payload.daily |> Maybe.map .displayLabel |> Maybe.withDefault "Daily"

                ( Weekly, Just payload ) ->
                    payload.weekly |> Maybe.map .rangeLabel |> Maybe.withDefault "Weekly"

                ( Monthly, Just payload ) ->
                    payload.monthly |> Maybe.map .monthLabel |> Maybe.withDefault "Monthly"

                _ ->
                    "Loading..."
    in
    div [ class "container", id "stats" ]
        [ headerView handlers ui
        , noticeView handlers ui.notice
        , if ui.settingsOpen then
            case ui.payload of
                Just payload ->
                    settingsPanelView handlers payload.config

                Nothing ->
                    text ""

          else
            text ""
        , periodTabsView handlers ui.period
        , navigatorView handlers ui.offset periodLabel
        , case ui.payload of
            Just payload ->
                case ui.period of
                    Daily ->
                        case payload.daily of
                            Just daily ->
                                dailyView handlers ui daily

                            Nothing ->
                                p [ class "stats-empty" ] [ text "No daily data available." ]

                    Monthly ->
                        case payload.monthly of
                            Just monthly ->
                                monthlyView handlers monthly

                            Nothing ->
                                p [ class "stats-empty" ] [ text "No monthly data available." ]

                    Weekly ->
                        case payload.weekly of
                            Just weekly ->
                                weeklyView handlers weekly

                            Nothing ->
                                p [ class "stats-empty" ] [ text "No weekly data available." ]

            Nothing ->
                p [ class "stats-empty" ] [ text "Loading study statistics..." ]
        ]


headerView : EventHandlers msg -> StatsUiState -> Html msg
headerView handlers ui =
    div [ class "stats-header" ]
        [ p [ class "drawer-heading stats-heading" ] [ text "Stats" ]
        , div [ class "stats-header-actions" ]
            [ if ui.period == Daily then
                button
                    [ class
                        ("stats-icon-btn"
                            ++ (if ui.adjustOpen then
                                    " is-active"

                                else
                                    ""
                               )
                        )
                    , onClick handlers.onToggleAdjustOpen
                    , title "Manual adjustment"
                    , type_ "button"
                    ]
                    [ text "+/-" ]

              else
                text ""
            , button
                [ class
                    ("stats-icon-btn"
                        ++ (if ui.settingsOpen then
                                " is-active"

                            else
                                ""
                           )
                    )
                , onClick handlers.onToggleSettingsOpen
                , title "Stats settings"
                , type_ "button"
                ]
                [ Svg.svg
                    [ SvgAttr.class "stats-gear-icon"
                    , SvgAttr.viewBox "0 0 24 24"
                    , SvgAttr.fill "none"
                    , SvgAttr.stroke "currentColor"
                    , SvgAttr.strokeWidth "2"
                    ]
                    [ Svg.circle [ SvgAttr.cx "12", SvgAttr.cy "12", SvgAttr.r "3" ] []
                    , Svg.path [ SvgAttr.d "M19.4 15a1.65 1.65 0 0 0 .33 1.82l.06.06a2 2 0 1 1-2.83 2.83l-.06-.06a1.65 1.65 0 0 0-1.82-.33 1.65 1.65 0 0 0-1 1.51V21a2 2 0 1 1-4 0v-.09A1.65 1.65 0 0 0 9 19.4a1.65 1.65 0 0 0-1.82.33l-.06.06a2 2 0 1 1-2.83-2.83l.06-.06a1.65 1.65 0 0 0 .33-1.82 1.65 1.65 0 0 0-1.51-1H3a2 2 0 1 1 0-4h.09A1.65 1.65 0 0 0 4.6 9a1.65 1.65 0 0 0-.33-1.82l-.06-.06a2 2 0 1 1 2.83-2.83l.06.06a1.65 1.65 0 0 0 1.82.33H9a1.65 1.65 0 0 0 1-1.51V3a2 2 0 1 1 4 0v.09a1.65 1.65 0 0 0 1 1.51 1.65 1.65 0 0 0 1.82-.33l.06-.06a2 2 0 1 1 2.83 2.83l-.06.06a1.65 1.65 0 0 0-.33 1.82V9c.26.6.85 1 1.51 1H21a2 2 0 1 1 0 4h-.09a1.65 1.65 0 0 0-1.51 1z" ] []
                    ]
                ]
            ]
        ]


noticeView : EventHandlers msg -> Maybe String -> Html msg
noticeView handlers maybeNotice =
    case maybeNotice of
        Just msgText ->
            div [ class "stats-notice" ]
                [ span [] [ text msgText ]
                , button
                    [ class "stats-notice-close"
                    , onClick handlers.onDismissNotice
                    , type_ "button"
                    ]
                    [ text "×" ]
                ]

        Nothing ->
            text ""


periodTabsView : EventHandlers msg -> StatsPeriod -> Html msg
periodTabsView handlers activePeriod =
    let
        tabBtn p labelStr =
            button
                [ class
                    ("stats-seg-btn"
                        ++ (if p == activePeriod then
                                " is-active"

                            else
                                ""
                           )
                    )
                , onClick (handlers.onChangePeriod p)
                , type_ "button"
                ]
                [ text labelStr ]
    in
    div [ class "stats-segmented" ]
        [ tabBtn Daily "Daily"
        , tabBtn Weekly "Weekly"
        , tabBtn Monthly "Monthly"
        ]


navigatorView : EventHandlers msg -> Int -> String -> Html msg
navigatorView handlers offset labelStr =
    div [ class "stats-nav" ]
        [ button
            [ class "stats-nav-btn"
            , onClick (handlers.onChangeOffset (offset - 1))
            , title "Previous"
            , type_ "button"
            ]
            [ text "‹" ]
        , span [ class "stats-nav-label" ] [ text labelStr ]
        , button
            [ class "stats-nav-btn"
            , disabled (offset >= 0)
            , onClick (handlers.onChangeOffset (min 0 (offset + 1)))
            , title "Next"
            , type_ "button"
            ]
            [ text "›" ]
        ]



-- SETTINGS PANEL


settingsPanelView : EventHandlers msg -> StatsConfig -> Html msg
settingsPanelView handlers cfg =
    let
        dailyHours =
            cfg.dailyGoalSecs // 3600

        dailyMins =
            modBy 60 (cfg.dailyGoalSecs // 60)

        weeklyHours =
            cfg.weeklyGoalSecs // 3600

        weeklyMins =
            modBy 60 (cfg.weeklyGoalSecs // 60)

        maxPauseMins =
            cfg.maxPauseGapSecs // 60

        parseNonNeg str =
            String.toInt str |> Maybe.withDefault 0 |> max 0

        dayLabels =
            [ "M", "T", "W", "T", "F", "S", "S" ]

        toggleStudyDay idx =
            let
                updatedDays =
                    List.indexedMap
                        (\i v ->
                            if i == idx then
                                not v

                            else
                                v
                        )
                        cfg.studyDays
            in
            handlers.onUpdateStatsConfig { cfg | studyDays = updatedDays }
    in
    div [ class "stats-card stats-settings" ]
        [ div [ class "stats-settings-row" ]
            [ span [ class "stats-label" ] [ text "Daily goal" ]
            , div [ class "stats-inline-inputs" ]
                [ input
                    [ class "stats-num-input"
                    , onInput (\v -> handlers.onUpdateStatsConfig { cfg | dailyGoalSecs = min 24 (parseNonNeg v) * 3600 + dailyMins * 60 })
                    , type_ "number"
                    , value (String.fromInt dailyHours)
                    ]
                    []
                , span [ class "stats-unit" ] [ text "h" ]
                , input
                    [ class "stats-num-input"
                    , onInput (\v -> handlers.onUpdateStatsConfig { cfg | dailyGoalSecs = dailyHours * 3600 + min 59 (parseNonNeg v) * 60 })
                    , type_ "number"
                    , value (String.fromInt dailyMins)
                    ]
                    []
                , span [ class "stats-unit" ] [ text "m" ]
                ]
            ]
        , div [ class "stats-settings-row" ]
            [ span [ class "stats-label" ] [ text "Weekly goal" ]
            , div [ class "stats-inline-inputs" ]
                [ input
                    [ class "stats-num-input"
                    , onInput (\v -> handlers.onUpdateStatsConfig { cfg | weeklyGoalSecs = min 168 (parseNonNeg v) * 3600 + weeklyMins * 60 })
                    , type_ "number"
                    , value (String.fromInt weeklyHours)
                    ]
                    []
                , span [ class "stats-unit" ] [ text "h" ]
                , input
                    [ class "stats-num-input"
                    , onInput (\v -> handlers.onUpdateStatsConfig { cfg | weeklyGoalSecs = weeklyHours * 3600 + min 59 (parseNonNeg v) * 60 })
                    , type_ "number"
                    , value (String.fromInt weeklyMins)
                    ]
                    []
                , span [ class "stats-unit" ] [ text "m" ]
                ]
            ]
        , div [ class "stats-settings-row" ]
            [ span [ class "stats-label" ] [ text "Study days" ]
            , div [ class "stats-day-pills" ]
                (List.indexedMap
                    (\idx lbl ->
                        let
                            active =
                                cfg.studyDays
                                    |> List.drop idx
                                    |> List.head
                                    |> Maybe.withDefault True
                        in
                        button
                            [ class
                                ("stats-day-pill"
                                    ++ (if active then
                                            " is-active"

                                        else
                                            ""
                                       )
                                )
                            , onClick (toggleStudyDay idx)
                            , type_ "button"
                            ]
                            [ text lbl ]
                    )
                    dayLabels
                )
            ]
        , div [ class "stats-settings-row" ]
            [ span [ class "stats-label" ] [ text "Day rollover" ]
            , select
                [ class "stats-select"
                , onInput (\v -> handlers.onUpdateStatsConfig { cfg | dayRolloverHour = clamp 0 12 (parseNonNeg v) })
                ]
                (List.range 0 12
                    |> List.map
                        (\h ->
                            option
                                [ selected (cfg.dayRolloverHour == h)
                                , value (String.fromInt h)
                                ]
                                [ text (formatHour h) ]
                        )
                )
            ]
        , div [ class "stats-settings-row" ]
            [ span [ class "stats-label" ] [ text "Max pause gap" ]
            , div [ class "stats-inline-inputs" ]
                [ input
                    [ class "stats-num-input"
                    , onInput (\v -> handlers.onUpdateStatsConfig { cfg | maxPauseGapSecs = min 240 (parseNonNeg v) * 60 })
                    , type_ "number"
                    , value (String.fromInt maxPauseMins)
                    ]
                    []
                , span [ class "stats-unit" ] [ text "min" ]
                ]
            ]
        , div [ class "stats-settings-row" ]
            [ span [ class "stats-label" ] [ text "Goal notification" ]
            , div
                [ class
                    ("checkbox"
                        ++ (if cfg.notifyOnDailyGoal then
                                " is-active"

                            else
                                ""
                           )
                    )
                , onClick (handlers.onUpdateStatsConfig { cfg | notifyOnDailyGoal = not cfg.notifyOnDailyGoal })
                ]
                []
            ]
        , div [ class "stats-backup-row" ]
            [ button
                [ class "stats-small-btn"
                , onClick (handlers.onExport "json")
                , type_ "button"
                ]
                [ text "Export JSON" ]
            , button
                [ class "stats-small-btn"
                , onClick (handlers.onExport "csv")
                , type_ "button"
                ]
                [ text "Export CSV" ]
            , button
                [ class "stats-small-btn"
                , onClick handlers.onImport
                , type_ "button"
                ]
                [ text "Import JSON" ]
            ]
        ]



-- DAILY VIEW


dailyView : EventHandlers msg -> StatsUiState -> DailyStatsView -> Html msg
dailyView handlers ui daily =
    let
        goalStatusText =
            if daily.dailyGoalSecs == 0 then
                "No daily goal set"

            else if daily.goalRemainingSecs > 0 then
                formatDuration daily.goalRemainingSecs ++ " left"

            else if daily.goalRemainingSecs == 0 then
                "Daily goal met"

            else
                "Goal met (+" ++ formatDuration (abs daily.goalRemainingSecs) ++ ")"

        paceText =
            if daily.weeklyGoalSecs == 0 then
                ""

            else if daily.weeklyNetSecs >= daily.weeklyGoalSecs then
                "Weekly goal reached"

            else
                "Pace: "
                    ++ formatDuration daily.weeklyRequiredDailySecs
                    ++ "/day ("
                    ++ String.fromInt daily.weeklyRemainingStudyDays
                    ++ (if daily.weeklyRemainingStudyDays == 1 then
                            " day left)"

                        else
                            " days left)"
                       )
    in
    div [ class "stats-content" ]
        [ if ui.adjustOpen then
            manualAdjustView handlers ui daily.studyDay

          else
            text ""
        , div [ class "stats-kpi-grid stats-kpi-grid--3" ]
            [ kpiCard "Net Focus" (formatDuration daily.netSecs) True
            , kpiCard "Gross Time" (formatDuration daily.grossSecs) False
            , kpiCard "Efficiency" (formatEfficiency daily.efficiencyPct) False
            ]
        , div [ class "stats-card" ]
            [ div [ class "stats-progress-head" ]
                [ span [ class "stats-label" ] [ text ("Goal: " ++ formatDuration daily.dailyGoalSecs) ]
                , span [ class "stats-accent-text" ] [ text goalStatusText ]
                ]
            , progressBar daily.goalProgressPct
            , div [ class "stats-sub-row" ]
                [ span [] [ text ("Break: " ++ formatDuration daily.breakSecs ++ " · Gap: " ++ formatDuration daily.pauseSecs) ]
                , if paceText /= "" then
                    span [] [ text paceText ]

                  else
                    text ""
                ]
            ]
        , labelBreakdownView daily.labelBreakdown
        , sessionsListView handlers daily.entries
        ]


manualAdjustView : EventHandlers msg -> StatsUiState -> String -> Html msg
manualAdjustView handlers ui studyDay =
    let
        parsedMins =
            String.toInt (String.trim ui.adjustMinutesInput)
                |> Maybe.withDefault 0
                |> abs
    in
    div [ class "stats-card stats-adjust" ]
        [ div [ class "stats-adjust-row" ]
            [ input
                [ class "stats-num-input stats-adjust-mins"
                , onInput handlers.onUpdateAdjustMinutes
                , placeholder "Min"
                , type_ "number"
                , value ui.adjustMinutesInput
                ]
                []
            , input
                [ class "stats-text-input"
                , onInput handlers.onUpdateAdjustLabel
                , placeholder "Label (optional)"
                , type_ "text"
                , value ui.adjustLabelInput
                ]
                []
            ]
        , label [ class "stats-check-row" ]
            [ input
                [ checked ui.adjustApplyToGross
                , onClick handlers.onToggleAdjustApplyToGross
                , type_ "checkbox"
                ]
                []
            , span [] [ text "Also adjust Gross Time" ]
            ]
        , div [ class "stats-adjust-actions" ]
            [ button
                [ class "stats-small-btn stats-small-btn--accent"
                , disabled (parsedMins <= 0)
                , onClick (handlers.onSubmitAdjustment studyDay (parsedMins * 60))
                , type_ "button"
                ]
                [ text ("+" ++ String.fromInt parsedMins ++ "m") ]
            , button
                [ class "stats-small-btn"
                , disabled (parsedMins <= 0)
                , onClick (handlers.onSubmitAdjustment studyDay (negate (parsedMins * 60)))
                , type_ "button"
                ]
                [ text ("-" ++ String.fromInt parsedMins ++ "m") ]
            ]
        ]


sessionsListView : EventHandlers msg -> List DailyEntry -> Html msg
sessionsListView handlers entries =
    div [ class "stats-card" ]
        [ p [ class "stats-section-title" ] [ text "Sessions" ]
        , if List.isEmpty entries then
            p [ class "stats-empty-inline" ] [ text "No sessions logged for this day." ]

          else
            div [ class "stats-entry-list" ] (List.map (entryRowView handlers) entries)
        ]


entryRowView : EventHandlers msg -> DailyEntry -> Html msg
entryRowView handlers entry =
    let
        isManual =
            entry.kind == Stats.ManualAdjustment

        displayLabel =
            if String.isEmpty entry.label then
                entryKindToString entry.kind

            else
                entry.label

        valueText =
            if isManual then
                formatSignedDuration entry.netSecs

            else if entry.kind == Stats.Focus then
                formatDuration entry.netSecs

            else
                formatDuration entry.grossSecs

        metaText =
            if isManual then
                if entry.grossSecs == 0 then
                    "Manual (Net only)"

                else
                    "Manual (Net & Gross)"

            else
                entry.startTime
                    ++ "–"
                    ++ entry.endTime
                    ++ " · "
                    ++ entryKindToString entry.kind
                    ++ (if entry.pauseSecs > 0 then
                            " · " ++ formatDuration entry.pauseSecs ++ " pause"

                        else
                            ""
                       )
    in
    div [ class "stats-entry-row" ]
        [ div [ class "stats-entry-info" ]
            [ span [ class "stats-entry-title" ] [ text displayLabel ]
            , span [ class "stats-entry-meta" ] [ text metaText ]
            ]
        , div [ class "stats-entry-right" ]
            [ span
                [ class
                    ("stats-entry-value"
                        ++ (if entry.kind == Stats.Focus || isManual then
                                " is-focus"

                            else
                                ""
                           )
                    )
                ]
                [ text valueText ]
            , if entry.canDelete then
                button
                    [ class "stats-entry-del"
                    , onClick (handlers.onDeleteEntry entry.id)
                    , title "Remove entry"
                    , type_ "button"
                    ]
                    [ text "×" ]

              else
                span [ class "stats-live-dot", title "Live session" ] []
            ]
        ]



-- WEEKLY VIEW


weeklyView : EventHandlers msg -> WeeklyStatsView -> Html msg
weeklyView handlers weekly =
    let
        goalText =
            if weekly.weeklyGoalSecs == 0 then
                "No weekly goal"

            else if weekly.remainingSecs > 0 then
                formatDuration weekly.remainingSecs
                    ++ " left · "
                    ++ formatDuration weekly.requiredDailySecs
                    ++ "/day ("
                    ++ String.fromInt weekly.remainingStudyDays
                    ++ "d)"

            else
                "Weekly goal met (+" ++ formatDuration (abs weekly.remainingSecs) ++ ")"
    in
    div [ class "stats-content" ]
        [ div [ class "stats-kpi-grid stats-kpi-grid--4" ]
            [ kpiCard "Net" (formatDuration weekly.totalNetSecs) True
            , kpiCard "Gross" (formatDuration weekly.totalGrossSecs) False
            , kpiCard "Avg/Day" (formatDuration weekly.avgDailyNetSecs) False
            , kpiCard "Eff." (formatEfficiency weekly.efficiencyPct) False
            ]
        , div [ class "stats-card" ]
            [ div [ class "stats-progress-head" ]
                [ span [ class "stats-label" ] [ text ("Goal: " ++ formatDuration weekly.weeklyGoalSecs) ]
                , span [ class "stats-accent-text" ] [ text (formatEfficiency weekly.goalProgressPct) ]
                ]
            , progressBar weekly.goalProgressPct
            , div [ class "stats-sub-row" ] [ span [] [ text goalText ] ]
            ]
        , div [ class "stats-card" ]
            [ p [ class "stats-section-title" ] [ text "Net vs Gross (click day to inspect)" ]
            , weeklyBarChartView handlers weekly
            ]
        , labelBreakdownView weekly.labelBreakdown
        ]


weeklyBarChartView : EventHandlers msg -> WeeklyStatsView -> Html msg
weeklyBarChartView handlers weekly =
    let
        maxSecs =
            weekly.days
                |> List.map (\d -> max d.grossSecs d.netSecs)
                |> List.maximum
                |> Maybe.withDefault 0
                |> max weekly.dailyGoalSecs
                |> max 60

        chartHeight =
            74

        barWidth =
            22

        slotWidth =
            40

        renderBar : Int -> WeekDayPoint -> Svg.Svg msg
        renderBar idx day =
            let
                x =
                    toFloat (idx * slotWidth + 9)

                grossH =
                    if day.grossSecs > 0 then
                        max 2 ((toFloat day.grossSecs / toFloat maxSecs) * chartHeight)

                    else
                        0

                netH =
                    if day.netSecs > 0 then
                        max 2 ((toFloat day.netSecs / toFloat maxSecs) * chartHeight)

                    else
                        0

                labelFill =
                    if day.isToday then
                        "var(--color-accent)"

                    else if day.isStudyDay then
                        "var(--color-foreground-darker)"

                    else
                        "var(--color-foreground-darkest)"

                tooltip =
                    day.studyDay ++ ": Net " ++ formatDuration day.netSecs ++ " / Gross " ++ formatDuration day.grossSecs
            in
            Svg.g
                [ SvgAttr.class "stats-bar-group"
                , onClick (handlers.onJumpToDayOffset day.dayOffsetFromToday)
                ]
                [ Svg.title [] [ Svg.text tooltip ]
                , Svg.rect
                    [ SvgAttr.x (String.fromFloat x)
                    , SvgAttr.y (String.fromFloat (chartHeight - grossH))
                    , SvgAttr.width (String.fromInt barWidth)
                    , SvgAttr.height (String.fromFloat grossH)
                    , SvgAttr.rx "3"
                    , SvgAttr.fill "var(--color-background-lightest)"
                    , SvgAttr.opacity
                        (if day.isStudyDay then
                            "0.45"

                         else
                            "0.22"
                        )
                    ]
                    []
                , Svg.rect
                    [ SvgAttr.x (String.fromFloat x)
                    , SvgAttr.y (String.fromFloat (chartHeight - netH))
                    , SvgAttr.width (String.fromInt barWidth)
                    , SvgAttr.height (String.fromFloat netH)
                    , SvgAttr.rx "3"
                    , SvgAttr.fill "var(--color-accent)"
                    , SvgAttr.opacity
                        (if day.isStudyDay || day.netSecs > 0 then
                            "0.95"

                         else
                            "0.4"
                        )
                    ]
                    []
                , Svg.text_
                    [ SvgAttr.x (String.fromFloat (x + toFloat barWidth / 2))
                    , SvgAttr.y (String.fromInt (chartHeight + 13))
                    , SvgAttr.textAnchor "middle"
                    , SvgAttr.fontSize "9"
                    , SvgAttr.fill labelFill
                    ]
                    [ Svg.text day.shortLabel ]
                ]
    in
    Svg.svg
        [ SvgAttr.class "stats-week-chart"
        , SvgAttr.viewBox "0 0 280 94"
        ]
        ((if weekly.dailyGoalSecs > 0 then
            let
                goalLineY =
                    chartHeight - (toFloat weekly.dailyGoalSecs / toFloat maxSecs) * chartHeight
            in
            [ Svg.line
                [ SvgAttr.x1 "0"
                , SvgAttr.x2 "280"
                , SvgAttr.y1 (String.fromFloat goalLineY)
                , SvgAttr.y2 (String.fromFloat goalLineY)
                , SvgAttr.stroke "var(--color-accent)"
                , SvgAttr.strokeDasharray "3 3"
                , SvgAttr.strokeWidth "0.8"
                , SvgAttr.opacity "0.5"
                ]
                []
            ]

          else
            []
         )
            ++ List.indexedMap renderBar weekly.days
        )



-- MONTHLY VIEW


monthlyView : EventHandlers msg -> MonthlyStatsView -> Html msg
monthlyView handlers monthly =
    let
        weekdayHeaders =
            [ "M", "T", "W", "T", "F", "S", "S" ]
                |> List.map (\lbl -> span [ class "stats-cal-head" ] [ text lbl ])

        emptySlots =
            List.repeat (max 0 monthly.leadingEmptySlots) (div [ class "stats-cal-cell is-empty" ] [])

        dayCells =
            List.map (monthCellView handlers) monthly.days

        bestDayText =
            case monthly.bestDay of
                Just bd ->
                    "Best: " ++ bd.displayLabel ++ " (" ++ formatDuration bd.netSecs ++ ")"

                Nothing ->
                    "No active days yet"
    in
    div [ class "stats-content" ]
        [ div [ class "stats-kpi-grid stats-kpi-grid--4" ]
            [ kpiCard "Net" (formatDuration monthly.totalNetSecs) True
            , kpiCard "Days" (String.fromInt monthly.activeDays) False
            , kpiCard "Avg" (formatDuration monthly.avgActiveDayNetSecs) False
            , kpiCard "Eff." (formatEfficiency monthly.efficiencyPct) False
            ]
        , div [ class "stats-card" ]
            [ div [ class "stats-sub-row stats-sub-row--top" ]
                [ span [] [ text bestDayText ]
                , span [ class "stats-accent-text" ] [ text ("Goal met: " ++ String.fromInt monthly.daysMetGoal ++ "d") ]
                ]
            , div [ class "stats-cal-grid" ] (weekdayHeaders ++ emptySlots ++ dayCells)
            ]
        , labelBreakdownView monthly.labelBreakdown
        ]


monthCellView : EventHandlers msg -> MonthDayCell -> Html msg
monthCellView handlers cell =
    let
        heatClass =
            "heat-" ++ String.fromInt (clamp 0 4 cell.intensity)

        tooltip =
            cell.studyDay
                ++ ": Net "
                ++ formatDuration cell.netSecs
                ++ " / Gross "
                ++ formatDuration cell.grossSecs
    in
    button
        [ class
            ("stats-cal-cell "
                ++ heatClass
                ++ (if cell.isToday then
                        " is-today"

                    else
                        ""
                   )
                ++ (if cell.metGoal then
                        " is-goal"

                    else
                        ""
                   )
            )
        , onClick (handlers.onJumpToDayOffset cell.dayOffsetFromToday)
        , title tooltip
        , type_ "button"
        ]
        [ text (String.fromInt cell.dayNum) ]



-- SHARED COMPONENTS


kpiCard : String -> String -> Bool -> Html msg
kpiCard lbl val accent =
    div [ class "stats-kpi-card" ]
        [ span
            [ class
                ("stats-kpi-value"
                    ++ (if accent then
                            " is-accent"

                        else
                            ""
                       )
                )
            ]
            [ text val ]
        , span [ class "stats-kpi-label" ] [ text lbl ]
        ]


progressBar : Float -> Html msg
progressBar pct =
    div [ class "stats-progress-track" ]
        [ div
            [ class "stats-progress-fill"
            , style "width" (String.fromFloat (clamp 0 100 pct) ++ "%")
            ]
            []
        ]


labelBreakdownView : List LabelSummary -> Html msg
labelBreakdownView items =
    if List.isEmpty items then
        text ""

    else
        div [ class "stats-card" ]
            [ p [ class "stats-section-title" ] [ text "By Label" ]
            , div [ class "stats-label-list" ]
                (List.map
                    (\item ->
                        div [ class "stats-label-item" ]
                            [ div [ class "stats-label-row" ]
                                [ span [ class "stats-entry-title" ] [ text item.label ]
                                , span [ class "stats-label-meta" ] [ text (formatDuration item.netSecs) ]
                                ]
                            , div [ class "stats-label-track" ]
                                [ div
                                    [ class "stats-label-fill"
                                    , style "width" (String.fromFloat (clamp 0 100 item.sharePct) ++ "%")
                                    ]
                                    []
                                ]
                            ]
                    )
                    items
                )
            ]
