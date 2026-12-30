module I18n exposing
    ( Language(..)
    , Translations
    , fromString
    , noticeText
    , swapDefaultLabel
    , toString
    , translations
    )

import SessionType exposing (SessionType(..))


type Language
    = En
    | PtBr


fromString : String -> Language
fromString raw =
    let
        lower =
            String.toLower raw
    in
    if lower == "en" || String.startsWith "en-" lower || String.startsWith "en_" lower then
        En

    else
        PtBr


toString : Language -> String
toString lang =
    case lang of
        En ->
            "en"

        PtBr ->
            "pt-BR"


defaultFocusLabel : Language -> String
defaultFocusLabel lang =
    case lang of
        En ->
            "Focus"

        PtBr ->
            "Foco"


defaultShortBreakLabel : Language -> String
defaultShortBreakLabel lang =
    case lang of
        En ->
            "Short break"

        PtBr ->
            "Pausa curta"


defaultLongBreakLabel : Language -> String
defaultLongBreakLabel lang =
    case lang of
        En ->
            "Long break"

        PtBr ->
            "Pausa longa"


swapDefaultLabel : SessionType -> Language -> Language -> String -> String
swapDefaultLabel sessionType oldLang newLang current =
    let
        getter =
            case sessionType of
                Focus ->
                    defaultFocusLabel

                LongBreak ->
                    defaultLongBreakLabel

                ShortBreak ->
                    defaultShortBreakLabel
    in
    if current == getter oldLang then
        getter newLang

    else
        current


noticeText : Language -> String -> String
noticeText lang code =
    if code == "settings_saved" then
        case lang of
            En ->
                "Stats settings saved"

            PtBr ->
                "Configurações salvas"

    else if code == "adjustment_saved" then
        case lang of
            En ->
                "Manual adjustment saved"

            PtBr ->
                "Ajuste manual salvo"

    else if code == "entry_removed" then
        case lang of
            En ->
                "Entry removed"

            PtBr ->
                "Registro removido"

    else if String.startsWith "exported:" code then
        let
            ext =
                String.toUpper (String.dropLeft 9 code)
        in
        case lang of
            En ->
                "Exported " ++ ext ++ " backup"

            PtBr ->
                "Backup " ++ ext ++ " exportado"

    else if String.startsWith "imported:" code then
        let
            count =
                String.dropLeft 9 code
                    |> String.toInt
                    |> Maybe.withDefault 0
        in
        case lang of
            En ->
                "Imported "
                    ++ String.fromInt count
                    ++ (if count == 1 then
                            " entry"

                        else
                            " entries"
                       )

            PtBr ->
                "Importado"
                    ++ (if count == 1 then
                            " 1 registro"

                        else
                            "s " ++ String.fromInt count ++ " registros"
                       )

    else
        code


type alias Translations =
    { aboutHeading : String
    , aboutSubtitle : String
    , aboutSupportHeading : String
    , aboutSupportLink : String
    , aboutVersionPrefix : String
    , aboutViewLicense : String
    , aboutViewReleaseNotes : String
    , adjustAlsoGross : String
    , adjustLabelPlaceholder : String
    , adjustMinPlaceholder : String
    , adjustTitle : String
    , autoQuitAfterFocus : String
    , autoQuitAfterLongBreak : String
    , autoQuitAfterShortBreak : String
    , autoQuitApp : String
    , autoQuitNever : String
    , autoStartBreak : String
    , autoStartOnStartup : String
    , autoStartWork : String
    , defaultFocusLabelTitle : String
    , defaultLongBreakLabelTitle : String
    , defaultShortBreakLabelTitle : String
    , desktopNotifications : String
    , entryKindFocus : String
    , entryKindLongBreak : String
    , entryKindManual : String
    , entryKindShortBreak : String
    , entryManualNetGross : String
    , entryManualNetOnly : String
    , entryPauseSuffix : String
    , entryRemoveTitle : String
    , generalHeading : String
    , languageLabel : String
    , maxSessionDuration : String
    , minimizeToTray : String
    , minimizeToTrayOnClose : String
    , navGetNews : String
    , navSettings : String
    , navSupport : String
    , notifFocusCompleted : String
    , notifLongBreakBody : String
    , notifLongBreakCompleted : String
    , notifShortBreakBody : String
    , notifShortBreakCompleted : String
    , notifStartFocusBody : String
    , notifStartMinutes : Int -> String -> String
    , resetDefaults : String
    , soundChooseCustom : String
    , soundCustomButton : String
    , soundDefaultButton : String
    , soundFocusLabel : String
    , soundHeading : String
    , soundLongBreakLabel : String
    , soundResetDefault : String
    , soundShortBreakLabel : String
    , soundStartSuffix : String
    , startMinimized : String
    , statsAvg : String
    , statsBestDayPrefix : String
    , statsBreakGap : String -> String -> String
    , statsByLabel : String
    , statsChartTitle : String
    , statsDaily : String
    , statsDailyGoalLabel : String
    , statsDailyGoalMet : String
    , statsDailyGoalMetSurplus : String -> String
    , statsDailyGoalNone : String
    , statsDailyGoalRemaining : String -> String
    , statsDayLetters : List String
    , statsDayRollover : String
    , statsDays : String
    , statsEffShort : String
    , statsEfficiency : String
    , statsExportCsv : String
    , statsExportJson : String
    , statsGoalMetDays : Int -> String
    , statsGoalNotification : String
    , statsGross : String
    , statsGrossShort : String
    , statsHeading : String
    , statsImportJson : String
    , statsLiveSession : String
    , statsLoading : String
    , statsMaxPauseGap : String
    , statsMinUnit : String
    , statsMonthly : String
    , statsNet : String
    , statsNetShort : String
    , statsNext : String
    , statsNoActiveDays : String
    , statsNoDailyData : String
    , statsNoMonthlyData : String
    , statsNoSessions : String
    , statsNoWeeklyData : String
    , statsPaceDaily : String -> Int -> String
    , statsPrevious : String
    , statsSessions : String
    , statsSettingsTitle : String
    , statsStudyDays : String
    , statsWeekly : String
    , statsWeeklyGoalLabel : String
    , statsWeeklyGoalMetSurplus : String -> String
    , statsWeeklyGoalNone : String
    , statsWeeklyGoalReached : String
    , statsWeeklyGoalRemaining : String -> String -> Int -> String
    , statsWeeklyTooltip : String -> String -> String -> String
    , systemStartupAutoStart : String
    , tabAbout : String
    , tabOptions : String
    , tabSounds : String
    , tabStats : String
    , tabText : String
    , tabThemes : String
    , tabTimer : String
    , textHeading : String
    , themesHeading : String
    , tickSoundsBreak : String
    , tickSoundsWork : String
    , timerAlwaysOnTop : String
    , timerFocus : String
    , timerHeading : String
    , timerLongBreak : String
    , timerMute : String
    , timerOr : String
    , timerResetRound : String
    , timerResetRoundTitle : String
    , timerResetSession : String
    , timerResetSessionTitle : String
    , timerRounds : String
    , timerShortBreak : String
    , timerSkipTitle : String
    }


translations : Language -> Translations
translations lang =
    case lang of
        En ->
            enTranslations

        PtBr ->
            ptBrTranslations


enTranslations : Translations
enTranslations =
    { aboutHeading = "About"
    , aboutSubtitle = "Formerly Pomodorolm"
    , aboutSupportHeading = "❤️ Support Concentré"
    , aboutSupportLink = "Support development on Ko-fi →"
    , aboutVersionPrefix = "Version: "
    , aboutViewLicense = "Licence, Documentation and Source Code"
    , aboutViewReleaseNotes = "(release notes)"
    , adjustAlsoGross = "Also adjust Gross Time"
    , adjustLabelPlaceholder = "Label (optional)"
    , adjustMinPlaceholder = "Min"
    , adjustTitle = "Manual adjustment"
    , autoQuitAfterFocus = "After Focus"
    , autoQuitAfterLongBreak = "After Long Break"
    , autoQuitAfterShortBreak = "After Short Break"
    , autoQuitApp = "Auto-quit App"
    , autoQuitNever = "Never"
    , autoStartBreak = "Auto-start Break Timer"
    , autoStartOnStartup = "Auto-start on App Startup"
    , autoStartWork = "Auto-start Work Timer"
    , defaultFocusLabelTitle = "Default focus label"
    , defaultLongBreakLabelTitle = "Default long break label"
    , defaultShortBreakLabelTitle = "Default short break label"
    , desktopNotifications = "Desktop Notifications"
    , entryKindFocus = "Focus"
    , entryKindLongBreak = "Long break"
    , entryKindManual = "Manual"
    , entryKindShortBreak = "Short break"
    , entryManualNetGross = "Manual (Net & Gross)"
    , entryManualNetOnly = "Manual (Net only)"
    , entryPauseSuffix = "pause"
    , entryRemoveTitle = "Remove entry"
    , generalHeading = "General Settings"
    , languageLabel = "Language"
    , maxSessionDuration = "Max Session Duration"
    , minimizeToTray = "Minimize to Tray"
    , minimizeToTrayOnClose = "Minimize to Tray on Close"
    , navGetNews = "Get latest news"
    , navSettings = "Settings"
    , navSupport = "Support development"
    , notifFocusCompleted = "Focus round completed"
    , notifLongBreakBody = "long break"
    , notifLongBreakCompleted = "Long break completed"
    , notifShortBreakBody = "short break"
    , notifShortBreakCompleted = "Short break completed"
    , notifStartFocusBody = "focus round"
    , notifStartMinutes =
        \minutes body ->
            "Start a "
                ++ String.fromInt minutes
                ++ " minute"
                ++ (if minutes > 1 then
                        "s"

                    else
                        ""
                   )
                ++ " "
                ++ body
    , resetDefaults = "Reset Defaults"
    , soundChooseCustom = "Choose custom sound"
    , soundCustomButton = "custom"
    , soundDefaultButton = "default"
    , soundFocusLabel = "Work session"
    , soundHeading = "Sound Settings"
    , soundLongBreakLabel = "Long break"
    , soundResetDefault = "Reset to default sound"
    , soundShortBreakLabel = "Short break"
    , soundStartSuffix = " start sound"
    , startMinimized = "Start minimized to Tray"
    , statsAvg = "Avg"
    , statsBestDayPrefix = "Best: "
    , statsBreakGap = \brk gap -> "Break: " ++ brk ++ " · Gap: " ++ gap
    , statsByLabel = "By Label"
    , statsChartTitle = "Net vs Gross (click day to inspect)"
    , statsDaily = "Daily"
    , statsDailyGoalLabel = "Daily goal"
    , statsDailyGoalMet = "Daily goal met"
    , statsDailyGoalMetSurplus = \s -> "Goal met (+" ++ s ++ ")"
    , statsDailyGoalNone = "No daily goal set"
    , statsDailyGoalRemaining = \s -> s ++ " left"
    , statsDayLetters = [ "M", "T", "W", "T", "F", "S", "S" ]
    , statsDayRollover = "Day rollover"
    , statsDays = "Days"
    , statsEffShort = "Eff."
    , statsEfficiency = "Efficiency"
    , statsExportCsv = "Export CSV"
    , statsExportJson = "Export JSON"
    , statsGoalMetDays = \d -> "Goal met: " ++ String.fromInt d ++ "d"
    , statsGoalNotification = "Goal notification"
    , statsGross = "Gross Time"
    , statsGrossShort = "Gross"
    , statsHeading = "Stats"
    , statsImportJson = "Import JSON"
    , statsLiveSession = "Live session"
    , statsLoading = "Loading study statistics..."
    , statsMaxPauseGap = "Max pause gap"
    , statsMinUnit = "min"
    , statsMonthly = "Monthly"
    , statsNet = "Net Focus"
    , statsNetShort = "Net"
    , statsNext = "Next"
    , statsNoActiveDays = "No active days yet"
    , statsNoDailyData = "No daily data available."
    , statsNoMonthlyData = "No monthly data available."
    , statsNoSessions = "No sessions logged for this day."
    , statsNoWeeklyData = "No weekly data available."
    , statsPaceDaily =
        \pace days ->
            "Pace: "
                ++ pace
                ++ "/day ("
                ++ String.fromInt days
                ++ (if days == 1 then
                        " day left)"

                    else
                        " days left)"
                   )
    , statsPrevious = "Previous"
    , statsSessions = "Sessions"
    , statsSettingsTitle = "Stats settings"
    , statsStudyDays = "Study days"
    , statsWeekly = "Weekly"
    , statsWeeklyGoalLabel = "Weekly goal"
    , statsWeeklyGoalMetSurplus = \s -> "Weekly goal met (+" ++ s ++ ")"
    , statsWeeklyGoalNone = "No weekly goal"
    , statsWeeklyGoalReached = "Weekly goal reached"
    , statsWeeklyGoalRemaining =
        \rem pace days ->
            rem ++ " left · " ++ pace ++ "/day (" ++ String.fromInt days ++ "d)"
    , statsWeeklyTooltip = \day net gross -> day ++ ": Net " ++ net ++ " / Gross " ++ gross
    , systemStartupAutoStart = "Start on System Startup"
    , tabAbout = "About"
    , tabOptions = "Options"
    , tabSounds = "Sounds"
    , tabStats = "Study Stats"
    , tabText = "Text"
    , tabThemes = "Themes"
    , tabTimer = "Timer Configuration"
    , textHeading = "Text Settings"
    , themesHeading = "Themes"
    , tickSoundsBreak = "Tick Sounds - Break"
    , tickSoundsWork = "Tick Sounds - Work"
    , timerAlwaysOnTop = "Always On Top"
    , timerFocus = "Focus"
    , timerHeading = "Timer"
    , timerLongBreak = "Long Break"
    , timerMute = "Mute"
    , timerOr = " or "
    , timerResetRound = "Reset round"
    , timerResetRoundTitle = "Reset current round"
    , timerResetSession = "session"
    , timerResetSessionTitle = "Reset the whole session"
    , timerRounds = "Rounds"
    , timerShortBreak = "Short Break"
    , timerSkipTitle = "Skip the current round"
    }


ptBrTranslations : Translations
ptBrTranslations =
    { aboutHeading = "Sobre"
    , aboutSubtitle = "Antigo Pomodorolm"
    , aboutSupportHeading = "❤️ Apoie o Concentré"
    , aboutSupportLink = "Apoiar desenvolvimento no Ko-fi →"
    , aboutVersionPrefix = "Versão: "
    , aboutViewLicense = "Licença, Documentação e Código-fonte"
    , aboutViewReleaseNotes = "(notas da versão)"
    , adjustAlsoGross = "Ajustar também Horas Brutas"
    , adjustLabelPlaceholder = "Rótulo (opcional)"
    , adjustMinPlaceholder = "Min"
    , adjustTitle = "Ajuste manual"
    , autoQuitAfterFocus = "Após Foco"
    , autoQuitAfterLongBreak = "Após Pausa Longa"
    , autoQuitAfterShortBreak = "Após Pausa Curta"
    , autoQuitApp = "Fechar app automaticamente"
    , autoQuitNever = "Nunca"
    , autoStartBreak = "Iniciar pausa automaticamente"
    , autoStartOnStartup = "Iniciar timer ao abrir o app"
    , autoStartWork = "Iniciar foco automaticamente"
    , defaultFocusLabelTitle = "Rótulo padrão de foco"
    , defaultLongBreakLabelTitle = "Rótulo padrão de pausa longa"
    , defaultShortBreakLabelTitle = "Rótulo padrão de pausa curta"
    , desktopNotifications = "Notificações na área de trabalho"
    , entryKindFocus = "Foco"
    , entryKindLongBreak = "Pausa longa"
    , entryKindManual = "Manual"
    , entryKindShortBreak = "Pausa curta"
    , entryManualNetGross = "Manual (Líquidas e Brutas)"
    , entryManualNetOnly = "Manual (só Líquidas)"
    , entryPauseSuffix = "pausa"
    , entryRemoveTitle = "Remover registro"
    , generalHeading = "Configurações Gerais"
    , languageLabel = "Idioma"
    , maxSessionDuration = "Duração máxima da sessão"
    , minimizeToTray = "Minimizar para a bandeja"
    , minimizeToTrayOnClose = "Minimizar para bandeja ao fechar"
    , navGetNews = "Ver novidades"
    , navSettings = "Configurações"
    , navSupport = "Apoiar o projeto"
    , notifFocusCompleted = "Ciclo de foco concluído"
    , notifLongBreakBody = "pausa longa"
    , notifLongBreakCompleted = "Pausa longa concluída"
    , notifShortBreakBody = "pausa curta"
    , notifShortBreakCompleted = "Pausa curta concluída"
    , notifStartFocusBody = "ciclo de foco"
    , notifStartMinutes =
        \minutes body ->
            "Iniciar "
                ++ body
                ++ " de "
                ++ String.fromInt minutes
                ++ (if minutes > 1 then
                        " minutos"

                    else
                        " minuto"
                   )
    , resetDefaults = "Restaurar padrões"
    , soundChooseCustom = "Escolher som personalizado"
    , soundCustomButton = "personalizado"
    , soundDefaultButton = "padrão"
    , soundFocusLabel = "Sessão de foco"
    , soundHeading = "Configurações de Som"
    , soundLongBreakLabel = "Pausa longa"
    , soundResetDefault = "Voltar ao som padrão"
    , soundShortBreakLabel = "Pausa curta"
    , soundStartSuffix = " (som inicial)"
    , startMinimized = "Iniciar minimizado na bandeja"
    , statsAvg = "Média"
    , statsBestDayPrefix = "Melhor dia: "
    , statsBreakGap = \brk gap -> "Pausa: " ++ brk ++ " · Intervalo: " ++ gap
    , statsByLabel = "Por rótulo"
    , statsChartTitle = "Líquidas vs Brutas (clique no dia)"
    , statsDaily = "Diário"
    , statsDailyGoalLabel = "Meta diária"
    , statsDailyGoalMet = "Meta diária atingida"
    , statsDailyGoalMetSurplus = \s -> "Meta atingida (+" ++ s ++ ")"
    , statsDailyGoalNone = "Sem meta diária"
    , statsDailyGoalRemaining = \s -> "Faltam " ++ s
    , statsDayLetters = [ "S", "T", "Q", "Q", "S", "S", "D" ]
    , statsDayRollover = "Virada do dia"
    , statsDays = "Dias"
    , statsEffShort = "Efic."
    , statsEfficiency = "Eficiência"
    , statsExportCsv = "Exportar CSV"
    , statsExportJson = "Exportar JSON"
    , statsGoalMetDays = \d -> "Meta atingida: " ++ String.fromInt d ++ "d"
    , statsGoalNotification = "Notificação de meta"
    , statsGross = "Brutas"
    , statsGrossShort = "Brutas"
    , statsHeading = "Estatísticas"
    , statsImportJson = "Importar JSON"
    , statsLiveSession = "Sessão ao vivo"
    , statsLoading = "Carregando estatísticas..."
    , statsMaxPauseGap = "Limite de pausa"
    , statsMinUnit = "min"
    , statsMonthly = "Mensal"
    , statsNet = "Líquidas"
    , statsNetShort = "Líquidas"
    , statsNext = "Próximo"
    , statsNoActiveDays = "Nenhum dia ativo ainda"
    , statsNoDailyData = "Sem dados diários."
    , statsNoMonthlyData = "Sem dados mensais."
    , statsNoSessions = "Nenhuma sessão registrada neste dia."
    , statsNoWeeklyData = "Sem dados semanais."
    , statsPaceDaily =
        \pace days ->
            "Ritmo: "
                ++ pace
                ++ "/dia ("
                ++ String.fromInt days
                ++ (if days == 1 then
                        " dia restante)"

                    else
                        " dias restantes)"
                   )
    , statsPrevious = "Anterior"
    , statsSessions = "Sessões"
    , statsSettingsTitle = "Configurações de estatísticas"
    , statsStudyDays = "Dias de estudo"
    , statsWeekly = "Semanal"
    , statsWeeklyGoalLabel = "Meta semanal"
    , statsWeeklyGoalMetSurplus = \s -> "Meta semanal atingida (+" ++ s ++ ")"
    , statsWeeklyGoalNone = "Sem meta semanal"
    , statsWeeklyGoalReached = "Meta semanal atingida"
    , statsWeeklyGoalRemaining =
        \rem pace days ->
            "Faltam " ++ rem ++ " · " ++ pace ++ "/dia (" ++ String.fromInt days ++ "d)"
    , statsWeeklyTooltip = \day net gross -> day ++ ": Líquidas " ++ net ++ " / Brutas " ++ gross
    , systemStartupAutoStart = "Iniciar com o sistema"
    , tabAbout = "Sobre"
    , tabOptions = "Opções"
    , tabSounds = "Sons"
    , tabStats = "Estatísticas"
    , tabText = "Textos"
    , tabThemes = "Temas"
    , tabTimer = "Configuração do Timer"
    , textHeading = "Configurações de Texto"
    , themesHeading = "Temas"
    , tickSoundsBreak = "Som de tique - Pausa"
    , tickSoundsWork = "Som de tique - Foco"
    , timerAlwaysOnTop = "Sempre no topo"
    , timerFocus = "Foco"
    , timerHeading = "Timer"
    , timerLongBreak = "Pausa longa"
    , timerMute = "Silenciar"
    , timerOr = " ou "
    , timerResetRound = "Reiniciar ciclo"
    , timerResetRoundTitle = "Reiniciar ciclo atual"
    , timerResetSession = "sessão"
    , timerResetSessionTitle = "Reiniciar toda a sessão"
    , timerRounds = "Ciclos"
    , timerShortBreak = "Pausa curta"
    , timerSkipTitle = "Pular ciclo atual"
    }
