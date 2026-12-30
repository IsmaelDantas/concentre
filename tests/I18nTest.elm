module I18nTest exposing (suite)

import Expect
import I18n exposing (Language(..))
import SessionType exposing (SessionType(..))
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "I18n"
        [ describe "fromString"
            [ test "defaults unknown or pt-BR values to PtBr" <|
                \_ ->
                    [ I18n.fromString "pt-BR"
                    , I18n.fromString "pt"
                    , I18n.fromString ""
                    , I18n.fromString "fr"
                    ]
                        |> Expect.equal [ PtBr, PtBr, PtBr, PtBr ]
            , test "recognizes English locales" <|
                \_ ->
                    [ I18n.fromString "en"
                    , I18n.fromString "en-US"
                    , I18n.fromString "en_GB"
                    ]
                        |> Expect.equal [ En, En, En ]
            ]
        , describe "swapDefaultLabel"
            [ test "swaps default labels between PT-BR and EN" <|
                \_ ->
                    [ I18n.swapDefaultLabel Focus PtBr En "Foco"
                    , I18n.swapDefaultLabel ShortBreak PtBr En "Pausa curta"
                    , I18n.swapDefaultLabel LongBreak PtBr En "Pausa longa"
                    , I18n.swapDefaultLabel Focus En PtBr "Focus"
                    , I18n.swapDefaultLabel ShortBreak En PtBr "Short break"
                    , I18n.swapDefaultLabel LongBreak En PtBr "Long break"
                    ]
                        |> Expect.equal [ "Focus", "Short break", "Long break", "Foco", "Pausa curta", "Pausa longa" ]
            , test "preserves custom user labels when switching language" <|
                \_ ->
                    I18n.swapDefaultLabel Focus PtBr En "Direito Constitucional"
                        |> Expect.equal "Direito Constitucional"
            ]
        , describe "noticeText"
            [ test "translates structured notice codes in PT-BR" <|
                \_ ->
                    [ I18n.noticeText PtBr "settings_saved"
                    , I18n.noticeText PtBr "adjustment_saved"
                    , I18n.noticeText PtBr "entry_removed"
                    , I18n.noticeText PtBr "exported:csv"
                    , I18n.noticeText PtBr "imported:1"
                    , I18n.noticeText PtBr "imported:3"
                    ]
                        |> Expect.equal
                            [ "Configurações salvas"
                            , "Ajuste manual salvo"
                            , "Registro removido"
                            , "Backup CSV exportado"
                            , "Importado 1 registro"
                            , "Importados 3 registros"
                            ]
            , test "translates structured notice codes in EN" <|
                \_ ->
                    [ I18n.noticeText En "settings_saved"
                    , I18n.noticeText En "exported:json"
                    , I18n.noticeText En "imported:1"
                    , I18n.noticeText En "imported:2"
                    ]
                        |> Expect.equal
                            [ "Stats settings saved"
                            , "Exported JSON backup"
                            , "Imported 1 entry"
                            , "Imported 2 entries"
                            ]
            ]
        ]
