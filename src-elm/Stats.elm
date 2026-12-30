module Stats exposing
    ( BestDay
    , DailyEntry
    , DailyStatsView
    , EntryKind(..)
    , LabelSummary
    , MonthDayCell
    , MonthlyStatsView
    , StatsConfig
    , StatsPayload
    , StatsPeriod(..)
    , StatsUiState
    , WeekDayPoint
    , WeeklyStatsView
    , defaultUiState
    , deleteEntryEncoder
    , entryKindToString
    , exportStatsEncoder
    , formatDuration
    , formatEfficiency
    , formatHour
    , formatSignedDuration
    , getStatsViewEncoder
    , importStatsEncoder
    , manualAdjustmentEncoder
    , payloadDecoder
    , updateStatsConfigEncoder
    )

import Json.Decode as Decode
import Json.Decode.Pipeline as Pipe
import Json.Encode as Encode


type StatsPeriod
    = Daily
    | Monthly
    | Weekly


periodToString : StatsPeriod -> String
periodToString period =
    case period of
        Daily ->
            "daily"

        Monthly ->
            "monthly"

        Weekly ->
            "weekly"


type EntryKind
    = Focus
    | LongBreak
    | ManualAdjustment
    | ShortBreak


entryKindToString : EntryKind -> String
entryKindToString kind =
    case kind of
        Focus ->
            "Focus"

        LongBreak ->
            "Long break"

        ManualAdjustment ->
            "Manual"

        ShortBreak ->
            "Short break"


type alias StatsConfig =
    { dailyGoalSecs : Int
    , dayRolloverHour : Int
    , maxPauseGapSecs : Int
    , notifyOnDailyGoal : Bool
    , studyDays : List Bool
    , weeklyGoalSecs : Int
    }


type alias LabelSummary =
    { grossSecs : Int
    , label : String
    , netSecs : Int
    , sharePct : Float
    }


type alias DailyEntry =
    { canDelete : Bool
    , completed : Bool
    , endTime : String
    , grossSecs : Int
    , id : String
    , kind : EntryKind
    , label : String
    , netSecs : Int
    , pauseSecs : Int
    , startTime : String
    }


type alias DailyStatsView =
    { breakSecs : Int
    , dailyGoalSecs : Int
    , displayLabel : String
    , efficiencyPct : Float
    , entries : List DailyEntry
    , goalProgressPct : Float
    , goalRemainingSecs : Int
    , grossSecs : Int
    , isToday : Bool
    , labelBreakdown : List LabelSummary
    , netSecs : Int
    , pauseSecs : Int
    , studyDay : String
    , weeklyGoalSecs : Int
    , weeklyNetSecs : Int
    , weeklyRemainingStudyDays : Int
    , weeklyRequiredDailySecs : Int
    }


type alias WeekDayPoint =
    { dayOffsetFromToday : Int
    , grossSecs : Int
    , isStudyDay : Bool
    , isToday : Bool
    , metGoal : Bool
    , netSecs : Int
    , shortLabel : String
    , studyDay : String
    }


type alias WeeklyStatsView =
    { avgDailyNetSecs : Int
    , dailyGoalSecs : Int
    , days : List WeekDayPoint
    , efficiencyPct : Float
    , goalProgressPct : Float
    , isCurrentWeek : Bool
    , labelBreakdown : List LabelSummary
    , rangeLabel : String
    , remainingSecs : Int
    , remainingStudyDays : Int
    , requiredDailySecs : Int
    , totalGrossSecs : Int
    , totalNetSecs : Int
    , weeklyGoalSecs : Int
    }


type alias BestDay =
    { displayLabel : String
    , netSecs : Int
    , studyDay : String
    }


type alias MonthDayCell =
    { dayNum : Int
    , dayOffsetFromToday : Int
    , grossSecs : Int
    , intensity : Int
    , isToday : Bool
    , metGoal : Bool
    , netSecs : Int
    , studyDay : String
    }


type alias MonthlyStatsView =
    { activeDays : Int
    , avgActiveDayNetSecs : Int
    , bestDay : Maybe BestDay
    , days : List MonthDayCell
    , daysMetGoal : Int
    , efficiencyPct : Float
    , isCurrentMonth : Bool
    , labelBreakdown : List LabelSummary
    , leadingEmptySlots : Int
    , monthLabel : String
    , totalGrossSecs : Int
    , totalNetSecs : Int
    }


type alias StatsPayload =
    { config : StatsConfig
    , daily : Maybe DailyStatsView
    , monthly : Maybe MonthlyStatsView
    , offset : Int
    , period : String
    , weekly : Maybe WeeklyStatsView
    }


type alias StatsUiState =
    { adjustApplyToGross : Bool
    , adjustLabelInput : String
    , adjustMinutesInput : String
    , adjustOpen : Bool
    , notice : Maybe String
    , offset : Int
    , payload : Maybe StatsPayload
    , period : StatsPeriod
    , settingsOpen : Bool
    , tickCounter : Int
    }


defaultUiState : StatsUiState
defaultUiState =
    { adjustApplyToGross = True
    , adjustLabelInput = ""
    , adjustMinutesInput = "25"
    , adjustOpen = False
    , notice = Nothing
    , offset = 0
    , payload = Nothing
    , period = Daily
    , settingsOpen = False
    , tickCounter = 0
    }



-- DECODERS


entryKindDecoder : Decode.Decoder EntryKind
entryKindDecoder =
    Decode.string
        |> Decode.andThen
            (\raw ->
                case raw of
                    "Focus" ->
                        Decode.succeed Focus

                    "LongBreak" ->
                        Decode.succeed LongBreak

                    "ManualAdjustment" ->
                        Decode.succeed ManualAdjustment

                    "ShortBreak" ->
                        Decode.succeed ShortBreak

                    other ->
                        Decode.fail ("Unknown EntryKind: " ++ other)
            )


configDecoder : Decode.Decoder StatsConfig
configDecoder =
    Decode.succeed StatsConfig
        |> Pipe.required "daily_goal_secs" Decode.int
        |> Pipe.required "day_rollover_hour" Decode.int
        |> Pipe.required "max_pause_gap_secs" Decode.int
        |> Pipe.required "notify_on_daily_goal" Decode.bool
        |> Pipe.required "study_days" (Decode.list Decode.bool)
        |> Pipe.required "weekly_goal_secs" Decode.int


labelSummaryDecoder : Decode.Decoder LabelSummary
labelSummaryDecoder =
    Decode.succeed LabelSummary
        |> Pipe.required "gross_secs" Decode.int
        |> Pipe.required "label" Decode.string
        |> Pipe.required "net_secs" Decode.int
        |> Pipe.required "share_pct" Decode.float


dailyEntryDecoder : Decode.Decoder DailyEntry
dailyEntryDecoder =
    Decode.succeed DailyEntry
        |> Pipe.required "can_delete" Decode.bool
        |> Pipe.required "completed" Decode.bool
        |> Pipe.required "end_time" Decode.string
        |> Pipe.required "gross_secs" Decode.int
        |> Pipe.required "id" Decode.string
        |> Pipe.required "kind" entryKindDecoder
        |> Pipe.required "label" Decode.string
        |> Pipe.required "net_secs" Decode.int
        |> Pipe.required "pause_secs" Decode.int
        |> Pipe.required "start_time" Decode.string


dailyStatsViewDecoder : Decode.Decoder DailyStatsView
dailyStatsViewDecoder =
    Decode.succeed DailyStatsView
        |> Pipe.required "break_secs" Decode.int
        |> Pipe.required "daily_goal_secs" Decode.int
        |> Pipe.required "display_label" Decode.string
        |> Pipe.required "efficiency_pct" Decode.float
        |> Pipe.required "entries" (Decode.list dailyEntryDecoder)
        |> Pipe.required "goal_progress_pct" Decode.float
        |> Pipe.required "goal_remaining_secs" Decode.int
        |> Pipe.required "gross_secs" Decode.int
        |> Pipe.required "is_today" Decode.bool
        |> Pipe.required "label_breakdown" (Decode.list labelSummaryDecoder)
        |> Pipe.required "net_secs" Decode.int
        |> Pipe.required "pause_secs" Decode.int
        |> Pipe.required "study_day" Decode.string
        |> Pipe.required "weekly_goal_secs" Decode.int
        |> Pipe.required "weekly_net_secs" Decode.int
        |> Pipe.required "weekly_remaining_study_days" Decode.int
        |> Pipe.required "weekly_required_daily_secs" Decode.int


weekDayPointDecoder : Decode.Decoder WeekDayPoint
weekDayPointDecoder =
    Decode.succeed WeekDayPoint
        |> Pipe.required "day_offset_from_today" Decode.int
        |> Pipe.required "gross_secs" Decode.int
        |> Pipe.required "is_study_day" Decode.bool
        |> Pipe.required "is_today" Decode.bool
        |> Pipe.required "met_goal" Decode.bool
        |> Pipe.required "net_secs" Decode.int
        |> Pipe.required "short_label" Decode.string
        |> Pipe.required "study_day" Decode.string


weeklyStatsViewDecoder : Decode.Decoder WeeklyStatsView
weeklyStatsViewDecoder =
    Decode.succeed WeeklyStatsView
        |> Pipe.required "avg_daily_net_secs" Decode.int
        |> Pipe.required "daily_goal_secs" Decode.int
        |> Pipe.required "days" (Decode.list weekDayPointDecoder)
        |> Pipe.required "efficiency_pct" Decode.float
        |> Pipe.required "goal_progress_pct" Decode.float
        |> Pipe.required "is_current_week" Decode.bool
        |> Pipe.required "label_breakdown" (Decode.list labelSummaryDecoder)
        |> Pipe.required "range_label" Decode.string
        |> Pipe.required "remaining_secs" Decode.int
        |> Pipe.required "remaining_study_days" Decode.int
        |> Pipe.required "required_daily_secs" Decode.int
        |> Pipe.required "total_gross_secs" Decode.int
        |> Pipe.required "total_net_secs" Decode.int
        |> Pipe.required "weekly_goal_secs" Decode.int


bestDayDecoder : Decode.Decoder BestDay
bestDayDecoder =
    Decode.succeed BestDay
        |> Pipe.required "display_label" Decode.string
        |> Pipe.required "net_secs" Decode.int
        |> Pipe.required "study_day" Decode.string


monthDayCellDecoder : Decode.Decoder MonthDayCell
monthDayCellDecoder =
    Decode.succeed MonthDayCell
        |> Pipe.required "day_num" Decode.int
        |> Pipe.required "day_offset_from_today" Decode.int
        |> Pipe.required "gross_secs" Decode.int
        |> Pipe.required "intensity" Decode.int
        |> Pipe.required "is_today" Decode.bool
        |> Pipe.required "met_goal" Decode.bool
        |> Pipe.required "net_secs" Decode.int
        |> Pipe.required "study_day" Decode.string


monthlyStatsViewDecoder : Decode.Decoder MonthlyStatsView
monthlyStatsViewDecoder =
    Decode.succeed MonthlyStatsView
        |> Pipe.required "active_days" Decode.int
        |> Pipe.required "avg_active_day_net_secs" Decode.int
        |> Pipe.optional "best_day" (Decode.nullable bestDayDecoder) Nothing
        |> Pipe.required "days" (Decode.list monthDayCellDecoder)
        |> Pipe.required "days_met_goal" Decode.int
        |> Pipe.required "efficiency_pct" Decode.float
        |> Pipe.required "is_current_month" Decode.bool
        |> Pipe.required "label_breakdown" (Decode.list labelSummaryDecoder)
        |> Pipe.required "leading_empty_slots" Decode.int
        |> Pipe.required "month_label" Decode.string
        |> Pipe.required "total_gross_secs" Decode.int
        |> Pipe.required "total_net_secs" Decode.int


payloadDecoder : Decode.Decoder StatsPayload
payloadDecoder =
    Decode.succeed StatsPayload
        |> Pipe.required "config" configDecoder
        |> Pipe.optional "daily" (Decode.nullable dailyStatsViewDecoder) Nothing
        |> Pipe.optional "monthly" (Decode.nullable monthlyStatsViewDecoder) Nothing
        |> Pipe.required "offset" Decode.int
        |> Pipe.required "period" Decode.string
        |> Pipe.optional "weekly" (Decode.nullable weeklyStatsViewDecoder) Nothing



-- ENCODERS


configEncoder : StatsConfig -> Encode.Value
configEncoder cfg =
    Encode.object
        [ ( "daily_goal_secs", Encode.int cfg.dailyGoalSecs )
        , ( "day_rollover_hour", Encode.int cfg.dayRolloverHour )
        , ( "max_pause_gap_secs", Encode.int cfg.maxPauseGapSecs )
        , ( "notify_on_daily_goal", Encode.bool cfg.notifyOnDailyGoal )
        , ( "study_days", Encode.list Encode.bool cfg.studyDays )
        , ( "weekly_goal_secs", Encode.int cfg.weeklyGoalSecs )
        ]


getStatsViewEncoder : { offset : Int, period : StatsPeriod } -> Encode.Value
getStatsViewEncoder args =
    Encode.object
        [ ( "offset", Encode.int args.offset )
        , ( "period", Encode.string (periodToString args.period) )
        ]


updateStatsConfigEncoder : { config : StatsConfig, offset : Int, period : StatsPeriod } -> Encode.Value
updateStatsConfigEncoder args =
    Encode.object
        [ ( "offset", Encode.int args.offset )
        , ( "period", Encode.string (periodToString args.period) )
        , ( "stats_config", configEncoder args.config )
        ]


manualAdjustmentEncoder :
    { applyToGross : Bool
    , deltaNetSecs : Int
    , label : String
    , offset : Int
    , period : StatsPeriod
    , studyDay : String
    }
    -> Encode.Value
manualAdjustmentEncoder args =
    Encode.object
        [ ( "apply_to_gross", Encode.bool args.applyToGross )
        , ( "delta_net_secs", Encode.int args.deltaNetSecs )
        , ( "label", Encode.string args.label )
        , ( "offset", Encode.int args.offset )
        , ( "period", Encode.string (periodToString args.period) )
        , ( "study_day", Encode.string args.studyDay )
        ]


deleteEntryEncoder : { entryId : String, offset : Int, period : StatsPeriod } -> Encode.Value
deleteEntryEncoder args =
    Encode.object
        [ ( "entry_id", Encode.string args.entryId )
        , ( "offset", Encode.int args.offset )
        , ( "period", Encode.string (periodToString args.period) )
        ]


exportStatsEncoder : String -> Encode.Value
exportStatsEncoder format =
    Encode.object
        [ ( "format", Encode.string format ) ]


importStatsEncoder : { merge : Bool, offset : Int, period : StatsPeriod } -> Encode.Value
importStatsEncoder args =
    Encode.object
        [ ( "merge", Encode.bool args.merge )
        , ( "offset", Encode.int args.offset )
        , ( "period", Encode.string (periodToString args.period) )
        ]



-- FORMATTERS


formatDuration : Int -> String
formatDuration secs =
    let
        safeSecs =
            max 0 secs

        totalMins =
            safeSecs // 60

        hours =
            totalMins // 60

        mins =
            modBy 60 totalMins
    in
    if hours > 0 && mins > 0 then
        String.fromInt hours ++ "h " ++ String.fromInt mins ++ "m"

    else if hours > 0 then
        String.fromInt hours ++ "h"

    else if totalMins > 0 then
        String.fromInt totalMins ++ "m"

    else if safeSecs > 0 then
        String.fromInt safeSecs ++ "s"

    else
        "0m"


formatSignedDuration : Int -> String
formatSignedDuration secs =
    if secs > 0 then
        "+" ++ formatDuration secs

    else if secs < 0 then
        "-" ++ formatDuration (abs secs)

    else
        "0m"


formatEfficiency : Float -> String
formatEfficiency pct =
    String.fromInt (round (clamp 0 100 pct)) ++ "%"


formatHour : Int -> String
formatHour hour =
    String.padLeft 2 '0' (String.fromInt hour) ++ ":00"
