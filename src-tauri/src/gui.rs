// Prevents additional console window on Windows in release, DO NOT REMOVE!!
#![cfg_attr(not(debug_assertions), windows_subsystem = "windows")]
// Fix for https://github.com/tauri-apps/tauri/issues/12382
#![allow(deprecated)]
use anyhow::Context;

use crate::config::Config;
use crate::error::CommandResult;
use crate::icon;
use crate::pomodoro;
use crate::sound;
use crate::stats;
use chrono::Utc;
use pomodoro::{Pomodoro, SessionStatus, SessionType};
use serde::{Deserialize, Serialize};
use std::fs;
use std::path::Path;
use std::sync::Arc;
use std::time::Duration;
use tauri::AppHandle;
use tauri::Runtime;
use tauri::menu::{MenuBuilder, MenuItemBuilder};
use tauri::tray::{MouseButton, MouseButtonState, TrayIconBuilder, TrayIconEvent};
use tauri::{Manager, path::BaseDirectory};
use tokio::sync::Mutex;
use tokio::time; // 1.3.0 //
pub struct AppState(Arc<Mutex<App>>);
pub struct AppMenuStates<R: Runtime>(std::sync::Mutex<MenuStates<R>>);
use futures::StreamExt;
use hex_color::HexColor;
use std::path::PathBuf;
use tauri::Emitter;
use tauri_plugin_notification::{NotificationExt, PermissionState};
use tokio_stream::wrappers::IntervalStream;

const TRAY_ID: &str = "app-tray";
// Tray icons are displayed at 16-48 px, 128 px leaves room for HiDPI screens
const TRAY_ICON_SIZE: u32 = 128;
// Fill percentage precision of the tray icon: a smaller change wouldn't be visible
const TRAY_ICON_FILL_STEPS: f32 = 200.0;

/// Last icon drawn in the tray, to avoid redrawing the same one every second.
struct TrayIconCache(std::sync::Mutex<Option<icon::AppIcon>>);

struct App {
    config: Config,
    config_dir_name: String,
    pomodoro: pomodoro::Pomodoro,
    stats: stats::StatsRuntime,
    current_focus_label: String,
}

fn now_ts() -> i64 {
    Utc::now().timestamp()
}

fn format_goal_duration(secs: u64) -> String {
    let total_mins = secs / 60;
    let h = total_mins / 60;
    let m = total_mins % 60;
    if h > 0 && m > 0 {
        format!("{h}h {m}m")
    } else if h > 0 {
        format!("{h}h")
    } else {
        format!("{m}m")
    }
}

struct MenuStates<R: Runtime> {
    quit_menu: tauri::menu::MenuItem<R>,
    skip_menu: tauri::menu::MenuItem<R>,
    toggle_visibility_menu: tauri::menu::MenuItem<R>,
    toggle_play_menu: tauri::menu::MenuItem<R>,
    is_visible: bool,
    is_running: bool,
    locale: stats::Locale,
}

fn apply_tray_menu_locale<R: Runtime>(guard: &MenuStates<R>) {
    let (skip_text, play_text, vis_text, quit_text) = match guard.locale {
        stats::Locale::PtBr => (
            "Pular",
            if guard.is_running {
                "Pausar"
            } else {
                "Iniciar"
            },
            if guard.is_visible {
                "Ocultar"
            } else {
                "Mostrar"
            },
            "Sair",
        ),
        stats::Locale::En => (
            "Skip",
            if guard.is_running { "Pause" } else { "Play" },
            if guard.is_visible { "Hide" } else { "Show" },
            "Quit",
        ),
    };

    if let Err(e) = guard.skip_menu.set_text(skip_text) {
        eprintln!("Error setting skip MenuItem title: {e:?}.");
    }
    if let Err(e) = guard.toggle_play_menu.set_text(play_text) {
        eprintln!("Error setting toggle_play MenuItem title: {e:?}.");
    }
    if let Err(e) = guard.toggle_visibility_menu.set_text(vis_text) {
        eprintln!("Error setting toggle_visibility MenuItem title: {e:?}.");
    }
    if let Err(e) = guard.quit_menu.set_text(quit_text) {
        eprintln!("Error setting quit MenuItem title: {e:?}.");
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
struct PlaySoundMessage {
    sound_id: String,
    quit_after_play: bool,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
struct Colors {
    accent: String,
    background: String,
    background_light: String,
    background_lightest: String,
    focus_round: String,
    focus_round_middle: String,
    focus_round_end: String,
    foreground: String,
    foreground_darker: String,
    foreground_darkest: String,
    long_round: String,
    short_round: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
struct Theme {
    colors: Colors,
    name: String,
}

impl From<JsonTheme> for Theme {
    fn from(json_theme: JsonTheme) -> Self {
        let (focus_round_middle, focus_round_end) = match (
            json_theme.colors.focus_round_middle,
            json_theme.colors.focus_round_end,
        ) {
            (Some(middle), Some(end)) => (middle, end),
            _ => match (
                HexColor::parse(json_theme.colors.short_round.as_str()),
                HexColor::parse(json_theme.colors.focus_round.as_str()),
            ) {
                // If middle or end are not provided, try to compute the middle color ourself
                // It will be the middle gradient between the focus round color and the short round
                // color
                (
                    Ok(HexColor {
                        r: r1,
                        g: g1,
                        b: b1,
                        a: _a1,
                    }),
                    Ok(HexColor {
                        r: r2,
                        g: g2,
                        b: b2,
                        a: _a2,
                    }),
                ) => {
                    // Middle of the 2 colors
                    let t = 0.5;
                    // Compute the middle gradient color
                    let r = ((1.0 - t) * r1 as f32 + t * r2 as f32).round() as u8;
                    let g = ((1.0 - t) * g1 as f32 + t * g2 as f32).round() as u8;
                    let b = ((1.0 - t) * b1 as f32 + t * b2 as f32).round() as u8;
                    // RGB to hex
                    (
                        format!("#{r:02X}{g:02X}{b:02X}"),
                        json_theme.colors.short_round.clone(),
                    )
                }
                _ => (
                    json_theme.colors.focus_round.clone(),
                    json_theme.colors.focus_round.clone(),
                ),
            },
        };

        Theme {
            colors: Colors {
                accent: json_theme.colors.accent,
                background: json_theme.colors.background,
                background_light: json_theme.colors.background_light,
                background_lightest: json_theme.colors.background_lightest,
                focus_round: json_theme.colors.focus_round,
                focus_round_middle,
                focus_round_end,
                foreground: json_theme.colors.foreground,
                foreground_darker: json_theme.colors.foreground_darker,
                foreground_darkest: json_theme.colors.foreground_darkest,
                long_round: json_theme.colors.long_round,
                short_round: json_theme.colors.short_round,
            },
            name: json_theme.name,
        }
    }
}

#[derive(Clone, Debug, Deserialize, Serialize)]
struct JsonColors {
    #[serde(rename = "--color-accent")]
    accent: String,
    #[serde(rename = "--color-background")]
    background: String,
    #[serde(rename = "--color-background-light")]
    background_light: String,
    #[serde(rename = "--color-background-lightest")]
    background_lightest: String,
    #[serde(rename = "--color-focus-round")]
    focus_round: String,
    #[serde(rename = "--color-focus-round-middle")]
    focus_round_middle: Option<String>,
    #[serde(rename = "--color-focus-round-end")]
    focus_round_end: Option<String>,
    #[serde(rename = "--color-foreground")]
    foreground: String,
    #[serde(rename = "--color-foreground-darker")]
    foreground_darker: String,
    #[serde(rename = "--color-foreground-darkest")]
    foreground_darkest: String,
    #[serde(rename = "--color-long-round")]
    long_round: String,
    #[serde(rename = "--color-short-round")]
    short_round: String,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
struct JsonTheme {
    colors: JsonColors,
    name: String,
}

#[derive(Debug, Deserialize)]
struct ElmNotification {
    body: String,
    title: String,
    red: u8,
    green: u8,
    blue: u8,
}

fn get_config_file_path<R: Runtime>(
    config_dir_name: &str,
    path: &tauri::path::PathResolver<R>,
) -> Result<PathBuf, tauri::Error> {
    let config_dir = get_config_dir(config_dir_name, path)?;
    Ok(Config::get_config_file_path(&config_dir, None))
}

fn get_config_dir<R: Runtime>(
    config_dir_name: &str,
    path: &tauri::path::PathResolver<R>,
) -> Result<PathBuf, tauri::Error> {
    path.resolve(format!("{config_dir_name}/"), BaseDirectory::Config)
}

fn toggle_main_window_visibility<R: Runtime>(app: &AppHandle<R>) {
    if let Some(window) = app.get_webview_window("main") {
        let is_visible = if window.is_visible().unwrap_or_default() {
            #[cfg(target_os = "macos")]
            let _ = app.hide();
            #[cfg(not(target_os = "macos"))]
            let _ = window.hide();
            false
        } else {
            #[cfg(target_os = "macos")]
            let _ = app.show();
            let _ = window.show();
            let _ = window.set_focus();
            true
        };

        let state: tauri::State<'_, AppMenuStates<R>> = app.state();

        let state_guard = state.0.lock();
        match state_guard {
            Ok(mut guard) => {
                guard.is_visible = is_visible;
                apply_tray_menu_locale(&guard);
            }
            Err(e) => eprintln!("Error getting state lock: {e:?}."),
        };
    }
}

pub fn run_app<R: Runtime>(config_dir_name: &str, _builder: tauri::Builder<R>) {
    let config_dir_name_owned = config_dir_name.to_string();

    tauri::Builder::default()
        .plugin(tauri_plugin_notification::init())
        .plugin(tauri_plugin_shell::init())
        .plugin(tauri_plugin_dialog::init())
        .plugin(tauri_plugin_single_instance::init(|app, _args, _cwd| {
            let window = app.get_webview_window("main").expect("no main window");

            let _ = window.show();
            let _ = window.set_focus();
        }))
        .setup(|app| {
            if app.notification().permission_state()? == PermissionState::Prompt {
                app.notification().request_permission()?;
            }

            fs::create_dir_all(app.path().app_data_dir()?)?;

            let config = read_config_from_disk(&config_dir_name_owned, app.path())?;
            let config_dir = get_config_dir(&config_dir_name_owned, app.path())?;
            let stats = stats::StatsRuntime::load_or_create(&config_dir);
            let current_focus_label = config.default_focus_label.clone();
            let locale = stats::Locale::from_str_lossy(&config.language);
            let is_visible = !config.start_minimized;

            #[cfg(target_os = "macos")]
            app.set_activation_policy(tauri::ActivationPolicy::Accessory);
            let (skip_txt, play_txt, vis_txt, quit_txt) = match locale {
                stats::Locale::PtBr => (
                    "Pular",
                    "Iniciar",
                    if is_visible { "Ocultar" } else { "Mostrar" },
                    "Sair",
                ),
                stats::Locale::En => (
                    "Skip",
                    "Play",
                    if is_visible { "Hide" } else { "Show" },
                    "Quit",
                ),
            };
            let quit = MenuItemBuilder::with_id("quit", quit_txt).build(app)?;
            let toggle_visibility =
                MenuItemBuilder::with_id("toggle_visibility", vis_txt).build(app)?;
            let skip = MenuItemBuilder::with_id("skip", skip_txt).build(app)?;
            let toggle_play = MenuItemBuilder::with_id("toggle_play", play_txt).build(app)?;

            let tray_menu = MenuBuilder::new(app)
                .item(&skip)
                .item(&toggle_play)
                .separator()
                .item(&toggle_visibility)
                .separator()
                .item(&quit)
                .build()?;

            if let Err(e) = TrayIconBuilder::with_id(TRAY_ID)
                .menu(&tray_menu)
                // Let me handle the left click
                .show_menu_on_left_click(false)
                .on_tray_icon_event(|tray, event| {
                    // Doesn’t work on Linux for now due to tauri limitations
                    if let TrayIconEvent::Click {
                        button: MouseButton::Left,
                        button_state: MouseButtonState::Up,
                        ..
                    } = event
                    {
                        toggle_main_window_visibility(tray.app_handle());
                    }
                })
                .on_menu_event(move |app, event| match event.id().as_ref() {
                    "quit" => {
                        let app_clone = app.clone();
                        tauri::async_runtime::spawn(async move {
                            let state: tauri::State<AppState> = app_clone.state();
                            let mut state_guard = state.0.lock().await;
                            state_guard.stats.on_interrupt(now_ts());
                            drop(state_guard);
                            app_clone.exit(0);
                        });
                    }
                    "toggle_play" => {
                        if let Some(window) = app.get_webview_window("main") {
                            let _ = window.emit("toggle-play", "");
                        }
                    }
                    "skip" => {
                        if let Some(window) = app.get_webview_window("main") {
                            let _ = window.emit("skip", "");
                        }
                    }
                    "toggle_visibility" => {
                        toggle_main_window_visibility(app);
                    }
                    _ => (),
                })
                .build(app)
            {
                eprintln!("Unable to create tray icon: {e}");
            }

            if let Some(window) = app.get_webview_window("main") {
                if config.start_minimized {
                    #[cfg(target_os = "macos")]
                    let _ = app.hide();
                    #[cfg(not(target_os = "macos"))]
                    let _ = window.hide();
                };

                let _ = window.set_always_on_top(config.always_on_top);
            }

            let pomodoro = pomodoro_state_from_config(&config);

            app.manage(AppState(Arc::new(Mutex::new(App {
                config: config.clone(),
                config_dir_name: config_dir_name_owned,
                pomodoro,
                stats,
                current_focus_label,
            }))));

            app.manage(AppMenuStates(std::sync::Mutex::new(MenuStates {
                quit_menu: quit,
                skip_menu: skip,
                toggle_visibility_menu: toggle_visibility,
                toggle_play_menu: toggle_play,
                is_visible,
                is_running: false,
                locale,
            })));

            app.manage(TrayIconCache(std::sync::Mutex::new(None)));

            let sound_file_path = get_sound_file("audio-tick", app.handle(), &config)
                .expect("Tick sound file not found.");
            let tick_player = sound::TickPlayer::spawn(sound_file_path);

            tauri::async_runtime::spawn(tick(app.handle().clone(), tick_player));

            #[cfg(desktop)]
            {
                use tauri_plugin_autostart::MacosLauncher;

                app.handle().plugin(tauri_plugin_autostart::init(
                    MacosLauncher::LaunchAgent,
                    Some(vec![]),
                ))?;
                manage_autostart(app.handle(), config.system_startup_auto_start)?;
            }

            Ok(())
        })
        .invoke_handler(tauri::generate_handler![
            add_manual_adjustment,
            change_icon,
            close_window,
            delete_stats_entry,
            export_stats,
            get_stats_view,
            handle_external_message,
            hide_window,
            import_stats,
            load_init_data,
            minimize_window,
            notify,
            play_sound_command,
            set_session_label,
            update_config,
            update_session_status,
            update_stats_config,
            quit
        ])
        .run(tauri::generate_context!())
        .expect("error while running tauri application");
}

fn manage_autostart(app_handle: &AppHandle, system_startup_auto_start: bool) -> anyhow::Result<()> {
    #[cfg(desktop)]
    {
        use tauri_plugin_autostart::ManagerExt;

        // Get the autostart manager
        let autostart_manager = app_handle.autolaunch();

        if system_startup_auto_start {
            // Always (re)register: the binary path may have changed
            // (e.g. if the binary is renamed from `pomodorolm` to `concentre` one day)
            autostart_manager.enable()?;
        } else if autostart_manager.is_enabled()? {
            autostart_manager.disable()?;
        }
    }
    Ok(())
}

fn read_config_from_disk<R: Runtime>(
    config_dir_name: &str,
    app_path: &tauri::path::PathResolver<R>,
) -> anyhow::Result<Config> {
    let config_dir = get_config_dir(config_dir_name, app_path)?;

    Config::get_or_create_from_disk(&config_dir, None)
}

fn pomodoro_config(config: &Config) -> pomodoro::Config {
    pomodoro::Config {
        auto_start_long_break_timer: config.auto_start_break_timer,
        auto_start_short_break_timer: config.auto_start_break_timer,
        auto_start_focus_timer: config.auto_start_work_timer,
        focus_duration: config.focus_duration,
        long_break_duration: config.long_break_duration,
        max_focus_rounds: config.max_round_number,
        short_break_duration: config.short_break_duration,
    }
}

fn pomodoro_state_from_config(config: &Config) -> Pomodoro {
    pomodoro::Pomodoro {
        config: pomodoro_config(config),
        ..pomodoro::Pomodoro::default()
    }
}

fn get_themes_for_directory(themes_path: PathBuf) -> Vec<PathBuf> {
    let mut themes_paths_bufs: Vec<PathBuf> = vec![];
    let themes_path_dir = fs::read_dir(themes_path.clone());

    match themes_path_dir {
        Ok(path_dir) => {
            for p in path_dir {
                match p {
                    Ok(p_ok) => themes_paths_bufs.push(p_ok.path()),
                    Err(e) => eprintln!("Error reading theme path dir: {e:?}."),
                }
            }
        }
        Err(e) => {
            eprintln!("Unable to read builtin themes path {themes_path:?}: {e:?}.");
        }
    }

    themes_paths_bufs
}

fn should_play_tick_sound(config: &Config, pomodoro: &Pomodoro) -> bool {
    match (
        pomodoro.current_session.status,
        pomodoro.current_session.session_type,
        config.tick_sounds_during_work,
        config.tick_sounds_during_break,
        config.muted,
    ) {
        // No tick sound configured
        (_, _, _, _, true) => false,
        (_, _, false, false, _) => false,
        (SessionStatus::Running, SessionType::Focus, true, _, _) => true,
        (SessionStatus::Running, SessionType::LongBreak, _, true, _) => true,
        (SessionStatus::Running, SessionType::ShortBreak, _, true, _) => true,
        _ => false,
    }
}
async fn tick(app_handle: AppHandle, tick_player: sound::TickPlayer) {
    let mut stream = IntervalStream::new(time::interval(Duration::from_secs(1)));

    let Some(window) = app_handle.get_webview_window("main") else {
        eprintln!("Impossible to get main window for tick sound");
        return;
    };

    while let Some(scheduled) = stream.next().await {
        // A late tick is a catch-up tick (tokio's default `MissedTickBehavior::Burst`):
        // count it, but don't play the sound, or the ticks would sound bunched together.
        let is_late = scheduled.elapsed() > Duration::from_millis(250);

        let state: tauri::State<AppState> = app_handle.state();
        let mut state_guard = state.0.lock().await;

        // Play the sound first: it's the part where latency is audible
        if !is_late && should_play_tick_sound(&state_guard.config, &state_guard.pomodoro) {
            let volume = state_guard
                .config
                .volume
                .map_or(if state_guard.config.muted { 0.0 } else { 1.0 }, |v| {
                    v as f32 / 100.0
                });
            tick_player.play(volume);
        }

        let prev_pomodoro = state_guard.pomodoro.clone();
        state_guard.pomodoro = pomodoro::tick(&prev_pomodoro);

        let app = &mut *state_guard;
        let goal_notice = app.stats.on_tick(
            now_ts(),
            &prev_pomodoro,
            &app.pomodoro,
            &app.current_focus_label,
        );
        let notify_enabled = state_guard.config.desktop_notifications;
        let locale = stats::Locale::from_str_lossy(&state_guard.config.language);
        let payload = state_guard.pomodoro.to_unborrowed();
        drop(state_guard);

        let _ = window.emit("external-message", payload);

        if let Some(notice) = goal_notice
            && notify_enabled
            && app_handle.notification().permission_state().ok() == Some(PermissionState::Granted)
        {
            let net_fmt = format_goal_duration(notice.net_secs);
            let goal_fmt = format_goal_duration(notice.daily_goal_secs);
            let (title, body) = match locale {
                stats::Locale::PtBr => (
                    "Meta diária de foco atingida",
                    format!("Você atingiu {net_fmt} de foco líquido hoje (meta: {goal_fmt})."),
                ),
                stats::Locale::En => (
                    "Daily Focus Goal Reached",
                    format!("You reached {net_fmt} of net focus today (goal: {goal_fmt})."),
                ),
            };
            let _ = app_handle
                .notification()
                .builder()
                .title(title)
                .body(body)
                .show();
        }
    }
}

#[tauri::command]
async fn change_icon<R: tauri::Runtime>(
    app_handle: tauri::AppHandle<R>,
    cache: tauri::State<'_, TrayIconCache>,
    red: u8,
    green: u8,
    blue: u8,
    fill_percentage: f32,
    paused: bool,
) -> CommandResult<()> {
    let icon = icon::AppIcon {
        width: TRAY_ICON_SIZE,
        height: TRAY_ICON_SIZE,
        red,
        green,
        blue,
        // Rounded so that the icon is only redrawn when the change is visible
        fill_percentage: (fill_percentage * TRAY_ICON_FILL_STEPS).round() / TRAY_ICON_FILL_STEPS,
        paused,
    };

    let mut last_icon = cache.0.lock().unwrap_or_else(|e| e.into_inner());
    if *last_icon == Some(icon) {
        return Ok(());
    }

    // Called every second: log errors instead of showing them to the user
    match update_tray_icon(&app_handle, &icon) {
        Ok(()) => *last_icon = Some(icon),
        Err(e) => eprintln!("Unable to update tray icon: {e:#}"),
    }

    Ok(())
}

fn update_tray_icon<R: tauri::Runtime>(
    app_handle: &tauri::AppHandle<R>,
    icon: &icon::AppIcon,
) -> anyhow::Result<()> {
    // No tray is a legit state: tray creation can fail at startup
    // (e.g. GNOME without AppIndicator), and it's already logged in `setup`.
    let Some(tray) = app_handle.tray_by_id(TRAY_ID) else {
        return Ok(());
    };

    // Build the image in memory
    let rgba = icon::render_icon(icon);
    let (width, height) = rgba.dimensions();
    let icon_img = tauri::image::Image::new_owned(rgba.into_raw(), width, height);

    // Don't let tauri choose where to store the temp icon path as it will by default store it to `/tmp`.
    // Setting it manually allows the tray icon to work properly in sandboxes env like Flatpak
    // where we can share XDG_DATA_HOME between the host and the sandboxed env
    // libappindicator will add the full path of the icon to the dbus message when changing it,
    // so the path needs to be the same between the host and the sandboxed env
    let local_data_path = app_handle
        .path()
        .resolve("tray-icon", BaseDirectory::AppLocalData)?;

    tray.set_temp_dir_path(Some(local_data_path))?;
    tray.set_icon(Some(icon_img))?;

    Ok(())
}

#[tauri::command]
async fn update_session_status<R: tauri::Runtime>(
    _app: tauri::AppHandle<R>,
    state: tauri::State<'_, AppMenuStates<R>>,
    status: String,
) -> CommandResult<()> {
    let mut guard = state.0.lock().unwrap_or_else(|e| e.into_inner());
    guard.is_running = status == "running";
    apply_tray_menu_locale(&guard);
    Ok(())
}

#[tauri::command]
async fn update_config(
    state: tauri::State<'_, AppState>,
    app_handle: tauri::AppHandle,
    config: Config,
) -> CommandResult<pomodoro::PomodoroUnborrowed> {
    let mut state_guard = state.0.lock().await;

    let config_file_pathbuf =
        get_config_file_path(&state_guard.config_dir_name, app_handle.path())?;
    let file_content = toml::to_string(&config)?;

    tokio::fs::write(&config_file_pathbuf, file_content)
        .await
        .with_context(|| format!("writing {}", config_file_pathbuf.display()))?;

    let old_default_focus_label = state_guard.config.default_focus_label.clone();
    state_guard.config = config.clone();
    state_guard.pomodoro.config = pomodoro_config(&config);
    if state_guard.current_focus_label == old_default_focus_label {
        state_guard.current_focus_label = config.default_focus_label.clone();
    }
    let new_locale = stats::Locale::from_str_lossy(&config.language);
    let snapshot = state_guard.pomodoro.to_unborrowed();
    drop(state_guard);

    if let Some(menu_state) = app_handle.try_state::<AppMenuStates<tauri::Wry>>() {
        let mut guard = menu_state.0.lock().unwrap_or_else(|e| e.into_inner());
        if guard.locale != new_locale {
            guard.locale = new_locale;
            apply_tray_menu_locale(&guard);
        }
    }

    // Manage autostart status
    if let Err(e) = manage_autostart(&app_handle, config.system_startup_auto_start) {
        eprintln!("Failed to manage autostart: {e:#}");
    }

    if let Some(window) = app_handle.get_webview_window("main")
        && let Err(e) = window.set_always_on_top(config.always_on_top)
    {
        eprintln!("Failed to set window always on top : {e:#}");
    }

    Ok(snapshot)
}

fn load_theme(path: &Path) -> anyhow::Result<Theme> {
    let file = fs::File::open(path).with_context(|| format!("opening {}", path.display()))?;
    let json_theme: JsonTheme =
        serde_json::from_reader(file).with_context(|| format!("parsing {}", path.display()))?;
    Ok(Theme::from(json_theme))
}

#[tauri::command]
async fn load_init_data(
    state: tauri::State<'_, AppState>,
    app_handle: tauri::AppHandle,
) -> CommandResult<(Config, Vec<Theme>, pomodoro::PomodoroUnborrowed)> {
    let state_guard = state.0.lock().await;

    let config_dir = get_config_dir(&state_guard.config_dir_name, app_handle.path())?;

    let config = Config::get_or_create_from_disk(&config_dir, None)?;

    let theme_resource_path = resolve_resource_path(&app_handle, String::from("themes/"))
        .context("resolving `themes/` resource")?;

    let mut themes_paths: Vec<PathBuf> = get_themes_for_directory(theme_resource_path);

    let custom_themes_path = app_handle.path().resolve(
        format!("{}/themes/", state_guard.config_dir_name),
        BaseDirectory::Config,
    );

    match custom_themes_path {
        Ok(path) => themes_paths.extend(get_themes_for_directory(path)),
        Err(e) => {
            eprintln!("Unable to resolve custom themes directory, skipping custom themes: {e}")
        }
    }

    let themes: Vec<Theme> = themes_paths
        .iter()
        .filter_map(|path| {
            load_theme(path)
                .inspect_err(|e| eprintln!("Skipping theme: {e:#}"))
                .ok()
        })
        .collect();

    Ok((config, themes, state_guard.pomodoro.to_unborrowed()))
}

#[tauri::command]
async fn play_sound_command(
    app_handle: tauri::AppHandle,
    play_sound_message: PlaySoundMessage,
) -> CommandResult<()> {
    let app = app_handle.clone();
    let state: tauri::State<AppState> = app.state();
    let state_guard = state.0.lock().await;

    let volume = state_guard
        .config
        .volume
        .map_or(if state_guard.config.muted { 0.0 } else { 1.0 }, |v| {
            v as f32 / 100.0
        });

    match get_sound_file(
        play_sound_message.sound_id.as_str(),
        &app_handle,
        &state_guard.config,
    ) {
        Some(sound_file) => {
            // Fail silently if we can't play sound file

            tauri::async_runtime::spawn_blocking(move || {
                let play_sound_file_result =
                    sound::play_sound_file(&sound_file.to_string_lossy(), volume);
                if play_sound_file_result.is_err() {
                    eprintln!(
                        "Unable to play sound file {sound_file:?}: {play_sound_file_result:?}"
                    );
                }
                if play_sound_message.quit_after_play {
                    let state: tauri::State<AppState> = app_handle.state();
                    let mut state_guard = state.0.blocking_lock();
                    state_guard.stats.on_interrupt(now_ts());
                    drop(state_guard);
                    app_handle.exit(0);
                }
            });
        }
        None => eprintln!(
            "Impossible to get sound file with id {}",
            play_sound_message.sound_id
        ),
    };

    Ok(())
}
#[tauri::command]
async fn quit(
    app_handle: tauri::AppHandle,
    state: tauri::State<'_, AppState>,
) -> CommandResult<()> {
    let mut state_guard = state.0.lock().await;
    state_guard.stats.on_interrupt(now_ts());
    drop(state_guard);
    app_handle.exit(0);
    Ok(())
}

#[tauri::command]
fn minimize_window<R: tauri::Runtime>(
    app: tauri::AppHandle<R>,
    app_menu: tauri::State<'_, AppMenuStates<R>>,
) -> CommandResult<()> {
    let mut guard = app_menu.0.lock().unwrap_or_else(|e| e.into_inner());
    if let Some(window) = app.get_webview_window("main") {
        window.minimize()?;
        guard.is_visible = false;
        apply_tray_menu_locale(&guard);
    }
    Ok(())
}

#[tauri::command]
fn hide_window<R: tauri::Runtime>(
    app: tauri::AppHandle<R>,
    app_menu: tauri::State<'_, AppMenuStates<R>>,
) -> CommandResult<()> {
    let mut guard = app_menu.0.lock().unwrap_or_else(|e| e.into_inner());
    if let Some(window) = app.get_webview_window("main") {
        #[cfg(target_os = "macos")]
        app.hide()?;
        #[cfg(not(target_os = "macos"))]
        window.hide()?;
        guard.is_visible = false;
        apply_tray_menu_locale(&guard);
    }
    Ok(())
}

#[tauri::command]
async fn close_window(
    app_handle: tauri::AppHandle,
    state: tauri::State<'_, AppState>,
) -> CommandResult<()> {
    {
        let mut state_guard = state.0.lock().await;
        state_guard.stats.on_interrupt(now_ts());
    }
    let window = app_handle
        .get_webview_window("main")
        .context("window not found")?;

    window.close().context("failed to close window")?;

    Ok(())
}

#[tauri::command]
async fn notify(app_handle: tauri::AppHandle, notification: ElmNotification) -> CommandResult<()> {
    if app_handle.notification().permission_state()? != PermissionState::Granted {
        return Ok(());
    }

    let data_dir = app_handle.path().app_data_dir()?;
    let icon_path = icon::create_icon(
        icon::AppIcon {
            width: 512,
            height: 512,
            red: notification.red,
            green: notification.green,
            blue: notification.blue,
            fill_percentage: 1_f32,
            paused: false,
        },
        &format!("{}/temp_icon_notification.png", data_dir.to_string_lossy()),
    )
    .map_err(anyhow::Error::msg)
    .context("creating notification icon")?;

    app_handle
        .notification()
        .builder()
        .title(notification.title)
        .body(notification.body)
        .icon(icon_path.to_string_lossy())
        .show()?;

    Ok(())
}

#[tauri::command]
async fn handle_external_message<R: tauri::Runtime>(
    app: tauri::AppHandle<R>,
    state: tauri::State<'_, AppState>,
    name: String,
) -> CommandResult<pomodoro::PomodoroUnborrowed> {
    let mut app_state_guard = state.0.lock().await;
    let now = now_ts();

    match name.as_str() {
        "pause" => {
            app_state_guard.pomodoro = pomodoro::pause(&app_state_guard.pomodoro);
            app_state_guard.stats.on_pause(now);
        }
        "play" => {
            app_state_guard.pomodoro = pomodoro::play(&app_state_guard.pomodoro);
            let session_type = app_state_guard.pomodoro.current_session.session_type;
            let label = app_state_guard.current_focus_label.clone();
            app_state_guard.stats.on_play(now, session_type, &label);
        }
        "quit" => {
            app_state_guard.stats.on_interrupt(now);
            let snapshot = app_state_guard.pomodoro.to_unborrowed();
            drop(app_state_guard);
            app.exit(0);
            return Ok(snapshot);
        }
        "reset_round" => {
            app_state_guard.stats.on_interrupt(now);
            app_state_guard.pomodoro = pomodoro::reset_round(&app_state_guard.pomodoro);
        }
        "reset_session" => {
            app_state_guard.stats.on_interrupt(now);
            app_state_guard.pomodoro = pomodoro::reset_session(&app_state_guard.pomodoro);
        }

        "skip" => {
            app_state_guard.stats.on_interrupt(now);
            app_state_guard.pomodoro = pomodoro::next(&app_state_guard.pomodoro);
            if app_state_guard.pomodoro.current_session.status == SessionStatus::Running {
                let session_type = app_state_guard.pomodoro.current_session.session_type;
                let label = app_state_guard.current_focus_label.clone();
                app_state_guard.stats.on_play(now, session_type, &label);
            }
        }
        message => return Err(anyhow::anyhow!("unknown message `{message}`").into()),
    }

    // Needed because Tauri doesn't play well with returning references
    // with async commands
    // https://v2.tauri.app/develop/calling-rust/#async-commands
    Ok(app_state_guard.pomodoro.to_unborrowed())
}

#[tauri::command]
async fn get_stats_view(
    state: tauri::State<'_, AppState>,
    period: String,
    offset: i32,
) -> CommandResult<stats::StatsPayload> {
    let app_state_guard = state.0.lock().await;
    let parsed = stats::StatsPeriod::from_str_lossy(&period);
    let locale = stats::Locale::from_str_lossy(&app_state_guard.config.language);
    Ok(app_state_guard
        .stats
        .build_payload(parsed, offset, now_ts(), locale))
}

#[tauri::command]
async fn update_stats_config(
    state: tauri::State<'_, AppState>,
    stats_config: stats::StatsConfig,
    period: String,
    offset: i32,
) -> CommandResult<stats::StatsPayload> {
    let mut app_state_guard = state.0.lock().await;
    app_state_guard.stats.update_config(stats_config)?;
    let parsed = stats::StatsPeriod::from_str_lossy(&period);
    let locale = stats::Locale::from_str_lossy(&app_state_guard.config.language);
    Ok(app_state_guard
        .stats
        .build_payload(parsed, offset, now_ts(), locale))
}

#[tauri::command]
async fn add_manual_adjustment(
    state: tauri::State<'_, AppState>,
    study_day: String,
    delta_net_secs: i64,
    apply_to_gross: bool,
    label: String,
    period: String,
    offset: i32,
) -> CommandResult<stats::StatsPayload> {
    let mut app_state_guard = state.0.lock().await;
    let now = now_ts();
    let locale = stats::Locale::from_str_lossy(&app_state_guard.config.language);
    app_state_guard.stats.add_manual_adjustment(
        now,
        &study_day,
        delta_net_secs,
        apply_to_gross,
        &label,
        locale,
    )?;
    let parsed = stats::StatsPeriod::from_str_lossy(&period);
    Ok(app_state_guard
        .stats
        .build_payload(parsed, offset, now, locale))
}

#[tauri::command]
async fn delete_stats_entry(
    state: tauri::State<'_, AppState>,
    entry_id: String,
    period: String,
    offset: i32,
) -> CommandResult<stats::StatsPayload> {
    let mut app_state_guard = state.0.lock().await;
    app_state_guard.stats.delete_entry(&entry_id)?;
    let parsed = stats::StatsPeriod::from_str_lossy(&period);
    let locale = stats::Locale::from_str_lossy(&app_state_guard.config.language);
    Ok(app_state_guard
        .stats
        .build_payload(parsed, offset, now_ts(), locale))
}

#[tauri::command]
async fn set_session_label(
    state: tauri::State<'_, AppState>,
    label: String,
) -> CommandResult<()> {
    let mut app_state_guard = state.0.lock().await;
    app_state_guard.current_focus_label = label.clone();
    app_state_guard.stats.update_active_label(&label);
    Ok(())
}

#[tauri::command]
async fn export_stats(
    state: tauri::State<'_, AppState>,
    format: String,
    file_path: String,
) -> CommandResult<()> {
    let app_state_guard = state.0.lock().await;
    let path = PathBuf::from(&file_path);
    match format.to_ascii_lowercase().as_str() {
        "csv" => app_state_guard.stats.export_csv(&path)?,
        _ => app_state_guard.stats.export_json(&path)?,
    }
    Ok(())
}

#[tauri::command]
async fn import_stats(
    state: tauri::State<'_, AppState>,
    file_path: String,
    merge: bool,
    period: String,
    offset: i32,
) -> CommandResult<(usize, stats::StatsPayload)> {
    let mut app_state_guard = state.0.lock().await;
    let path = PathBuf::from(&file_path);
    let count = app_state_guard.stats.import_json(&path, merge)?;
    let parsed = stats::StatsPeriod::from_str_lossy(&period);
    let locale = stats::Locale::from_str_lossy(&app_state_guard.config.language);
    Ok((
        count,
        app_state_guard
            .stats
            .build_payload(parsed, offset, now_ts(), locale),
    ))
}

fn resolve_resource_path(
    app_handle: &AppHandle,
    path_to_resolve: String,
) -> Result<PathBuf, tauri::Error> {
    let mut resolved_path = app_handle
        .path()
        .resolve(path_to_resolve.clone(), BaseDirectory::Resource);

    #[cfg(target_os = "linux")]
    {
        let flatpak = std::env::var_os("FLATPAK");

        if flatpak.is_some() {
            let package_info = app_handle.package_info();

            resolved_path = Ok(PathBuf::from(format!(
                "/app/lib/{}/{}",
                package_info.crate_name, path_to_resolve
            )));
        }
    }

    if resolved_path.is_err() {
        eprintln!("Unable to resolve `{path_to_resolve}` resource.");
    }

    resolved_path
}

fn get_sound_file<'a>(
    sound_id: &'a str,
    app_handle: &AppHandle,
    config: &'a Config,
) -> Option<PathBuf> {
    match sound_id {
        "audio-long-break" => match &config.long_break_audio {
            Some(path) => Some(PathBuf::from(path)),
            None => {
                resolve_resource_path(app_handle, format!("audio/{}", "alert-long-break.mp3")).ok()
            }
        },
        "audio-short-break" => match &config.short_break_audio {
            Some(path) => Some(PathBuf::from(path)),
            None => {
                resolve_resource_path(app_handle, format!("audio/{}", "alert-short-break.mp3")).ok()
            }
        },
        "audio-work" => match &config.focus_audio {
            Some(path) => Some(PathBuf::from(path)),
            None => resolve_resource_path(app_handle, format!("audio/{}", "alert-work.mp3")).ok(),
        },
        "audio-tick" => resolve_resource_path(app_handle, format!("audio/{}", "tick.mp3")).ok(),
        _ => None,
    }
}
