module StatsTest exposing (suite)

import Expect
import Json exposing (ExternalMessage(..), externalMessageDecoder)
import Json.Decode as Decode
import Stats
import Test exposing (Test, describe, test)


sampleDailyPayloadJson : String
sampleDailyPayloadJson =
    """{
  "stats_payload": {
    "period": "daily",
    "offset": 0,
    "config": {
      "daily_goal_secs": 14400,
      "weekly_goal_secs": 86400,
      "day_rollover_hour": 3,
      "max_pause_gap_secs": 1800,
      "study_days": [true, true, true, true, true, true, false],
      "notify_on_daily_goal": true
    },
    "daily": {
      "study_day": "2026-12-30",
      "display_label": "Today · Dec 30",
      "is_today": true,
      "net_secs": 3600,
      "gross_secs": 4500,
      "break_secs": 600,
      "pause_secs": 300,
      "efficiency_pct": 80.0,
      "daily_goal_secs": 14400,
      "goal_progress_pct": 25.0,
      "goal_remaining_secs": 10800,
      "weekly_net_secs": 7200,
      "weekly_goal_secs": 86400,
      "weekly_remaining_study_days": 4,
      "weekly_required_daily_secs": 19800,
      "label_breakdown": [
        { "label": "Law", "net_secs": 3600, "gross_secs": 3900, "share_pct": 100.0 }
      ],
      "entries": [
        {
          "id": "s-1",
          "kind": "Focus",
          "label": "Law",
          "start_time": "09:00",
          "end_time": "10:00",
          "net_secs": 3600,
          "gross_secs": 3900,
          "pause_secs": 300,
          "completed": true,
          "can_delete": true
        }
      ]
    },
    "weekly": null,
    "monthly": null
  },
  "stats_notice": "Manual adjustment saved"
}"""


suite : Test
suite =
    describe "Stats module"
        [ describe "formatters"
            [ test "formatDuration handles hours, minutes, seconds, and zero" <|
                \_ ->
                    [ Stats.formatDuration 0
                    , Stats.formatDuration 45
                    , Stats.formatDuration 1500
                    , Stats.formatDuration 3600
                    , Stats.formatDuration 5400
                    ]
                        |> Expect.equal [ "0m", "45s", "25m", "1h", "1h 30m" ]
            , test "formatSignedDuration prefixes signs" <|
                \_ ->
                    [ Stats.formatSignedDuration 1500
                    , Stats.formatSignedDuration -600
                    , Stats.formatSignedDuration 0
                    ]
                        |> Expect.equal [ "+25m", "-10m", "0m" ]
            , test "formatEfficiency clamps between 0 and 100" <|
                \_ ->
                    [ Stats.formatEfficiency -5.0
                    , Stats.formatEfficiency 83.4
                    , Stats.formatEfficiency 120.0
                    ]
                        |> Expect.equal [ "0%", "83%", "100%" ]
            , test "formatHour pads single digits" <|
                \_ ->
                    [ Stats.formatHour 0, Stats.formatHour 3, Stats.formatHour 12 ]
                        |> Expect.equal [ "00:00", "03:00", "12:00" ]
            ]
        , describe "decoders"
            [ test "decodes combined stats_payload and stats_notice" <|
                \_ ->
                    case Decode.decodeString externalMessageDecoder sampleDailyPayloadJson of
                        Ok (StatsPayloadMsg payload maybeNotice) ->
                            Expect.all
                                [ \_ -> Expect.equal (Just "Manual adjustment saved") maybeNotice
                                , \_ -> Expect.equal "daily" payload.period
                                , \_ -> Expect.equal 3 payload.config.dayRolloverHour
                                , \_ ->
                                    payload.daily
                                        |> Maybe.map .efficiencyPct
                                        |> Expect.equal (Just 80.0)
                                ]
                                ()

                        _ ->
                            Expect.fail "Expected StatsPayloadMsg with notice"
            , test "decodes standalone stats_notice" <|
                \_ ->
                    Decode.decodeString externalMessageDecoder """{"stats_notice":"Exported JSON backup"}"""
                        |> Expect.equal (Ok (StatsNoticeMsg "Exported JSON backup"))
            ]
        ]
