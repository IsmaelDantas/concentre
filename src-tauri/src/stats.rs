use anyhow::{Context, Result};
use chrono::{DateTime, Datelike, Duration as ChronoDuration, FixedOffset, Local, NaiveDate, TimeZone};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};

use crate::pomodoro::{Pomodoro, SessionStatus, SessionType};

const STATS_FILE_NAME: &str = "stats.json";
const CHECKPOINT_INTERVAL_TICKS: u64 = 15;
const MAX_ROLLOVER_HOUR: u8 = 12;

fn default_version() -> u32 {
    1
}

fn default_daily_goal_secs() -> u64 {
    4 * 3600
}

fn default_weekly_goal_secs() -> u64 {
    24 * 3600
}

fn default_max_pause_gap_secs() -> u64 {
    30 * 60
}

fn default_study_days() -> [bool; 7] {
    [true; 7]
}

fn default_true() -> bool {
    true
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct StatsConfig {
    #[serde(default = "default_daily_goal_secs")]
    pub daily_goal_secs: u64,
    #[serde(default = "default_weekly_goal_secs")]
    pub weekly_goal_secs: u64,
    #[serde(default)]
    pub day_rollover_hour: u8,
    #[serde(default = "default_max_pause_gap_secs")]
    pub max_pause_gap_secs: u64,
    #[serde(default = "default_study_days")]
    pub study_days: [bool; 7],
    #[serde(default = "default_true")]
    pub notify_on_daily_goal: bool,
}

impl Default for StatsConfig {
    fn default() -> Self {
        Self {
            daily_goal_secs: default_daily_goal_secs(),
            weekly_goal_secs: default_weekly_goal_secs(),
            day_rollover_hour: 0,
            max_pause_gap_secs: default_max_pause_gap_secs(),
            study_days: default_study_days(),
            notify_on_daily_goal: true,
        }
    }
}

impl StatsConfig {
    pub fn sanitized(mut self) -> Self {
        self.day_rollover_hour = self.day_rollover_hour.min(MAX_ROLLOVER_HOUR);
        self
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum EntryKind {
    Focus,
    ShortBreak,
    LongBreak,
    ManualAdjustment,
}

impl EntryKind {
    fn from_session_type(st: SessionType) -> Self {
        match st {
            SessionType::Focus => EntryKind::Focus,
            SessionType::ShortBreak => EntryKind::ShortBreak,
            SessionType::LongBreak => EntryKind::LongBreak,
        }
    }

    fn as_str(self) -> &'static str {
        match self {
            EntryKind::Focus => "Focus",
            EntryKind::ShortBreak => "ShortBreak",
            EntryKind::LongBreak => "LongBreak",
            EntryKind::ManualAdjustment => "ManualAdjustment",
        }
    }

    fn is_manual(self) -> bool {
        matches!(self, EntryKind::ManualAdjustment)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct StudyEntry {
    pub id: String,
    pub study_day: String,
    pub started_at: i64,
    pub ended_at: i64,
    pub kind: EntryKind,
    pub focus_secs: i64,
    pub break_secs: i64,
    #[serde(default)]
    pub pause_gaps_secs: Vec<u64>,
    #[serde(default)]
    pub manual_gross_secs: i64,
    #[serde(default)]
    pub label: String,
    #[serde(default)]
    pub completed: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct StatsStore {
    #[serde(default = "default_version")]
    pub version: u32,
    #[serde(default)]
    pub config: StatsConfig,
    #[serde(default)]
    pub entries: Vec<StudyEntry>,
    #[serde(default)]
    pub last_goal_notified_day: Option<String>,
}

impl Default for StatsStore {
    fn default() -> Self {
        Self {
            version: default_version(),
            config: StatsConfig::default(),
            entries: Vec::new(),
            last_goal_notified_day: None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct GoalReachedNotice {
    pub daily_goal_secs: u64,
    pub net_secs: u64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StatsPeriod {
    Daily,
    Weekly,
    Monthly,
}

impl StatsPeriod {
    pub fn from_str_lossy(s: &str) -> Self {
        match s.to_ascii_lowercase().as_str() {
            "weekly" => StatsPeriod::Weekly,
            "monthly" => StatsPeriod::Monthly,
            _ => StatsPeriod::Daily,
        }
    }

    pub fn as_str(self) -> &'static str {
        match self {
            StatsPeriod::Daily => "daily",
            StatsPeriod::Weekly => "weekly",
            StatsPeriod::Monthly => "monthly",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Locale {
    PtBr,
    En,
}

impl Locale {
    pub fn from_str_lossy(s: &str) -> Self {
        let lower = s.to_ascii_lowercase();
        if lower == "en" || lower.starts_with("en-") || lower.starts_with("en_") {
            Locale::En
        } else {
            Locale::PtBr
        }
    }

    fn short_month(self, month: u32) -> &'static str {
        match self {
            Locale::PtBr => match month {
                1 => "Jan",
                2 => "Fev",
                3 => "Mar",
                4 => "Abr",
                5 => "Mai",
                6 => "Jun",
                7 => "Jul",
                8 => "Ago",
                9 => "Set",
                10 => "Out",
                11 => "Nov",
                _ => "Dez",
            },
            Locale::En => match month {
                1 => "Jan",
                2 => "Feb",
                3 => "Mar",
                4 => "Apr",
                5 => "May",
                6 => "Jun",
                7 => "Jul",
                8 => "Aug",
                9 => "Sep",
                10 => "Oct",
                11 => "Nov",
                _ => "Dec",
            },
        }
    }

    fn full_month(self, month: u32) -> &'static str {
        match self {
            Locale::PtBr => match month {
                1 => "Janeiro",
                2 => "Fevereiro",
                3 => "Março",
                4 => "Abril",
                5 => "Maio",
                6 => "Junho",
                7 => "Julho",
                8 => "Agosto",
                9 => "Setembro",
                10 => "Outubro",
                11 => "Novembro",
                _ => "Dezembro",
            },
            Locale::En => match month {
                1 => "January",
                2 => "February",
                3 => "March",
                4 => "April",
                5 => "May",
                6 => "June",
                7 => "July",
                8 => "August",
                9 => "September",
                10 => "October",
                11 => "November",
                _ => "December",
            },
        }
    }

    fn short_weekday(self, idx_mon_zero: usize) -> &'static str {
        const PT: [&str; 7] = ["Seg", "Ter", "Qua", "Qui", "Sex", "Sáb", "Dom"];
        const EN: [&str; 7] = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"];
        match self {
            Locale::PtBr => PT[idx_mon_zero.min(6)],
            Locale::En => EN[idx_mon_zero.min(6)],
        }
    }

    fn format_day_month(self, date: NaiveDate) -> String {
        match self {
            Locale::PtBr => format!("{:02} {}", date.day(), self.short_month(date.month())),
            Locale::En => format!("{} {:02}", self.short_month(date.month()), date.day()),
        }
    }

    fn default_manual_label(self) -> &'static str {
        match self {
            Locale::PtBr => "Ajuste manual",
            Locale::En => "Manual adjustment",
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LabelSummary {
    pub label: String,
    pub net_secs: u64,
    pub gross_secs: u64,
    pub share_pct: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DailyEntryDto {
    pub id: String,
    pub kind: EntryKind,
    pub label: String,
    pub start_time: String,
    pub end_time: String,
    pub net_secs: i64,
    pub gross_secs: i64,
    pub pause_secs: u64,
    pub completed: bool,
    pub can_delete: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DailyStatsView {
    pub study_day: String,
    pub display_label: String,
    pub is_today: bool,
    pub net_secs: u64,
    pub gross_secs: u64,
    pub break_secs: u64,
    pub pause_secs: u64,
    pub efficiency_pct: f64,
    pub daily_goal_secs: u64,
    pub goal_progress_pct: f64,
    pub goal_remaining_secs: i64,
    pub weekly_net_secs: u64,
    pub weekly_goal_secs: u64,
    pub weekly_remaining_study_days: u8,
    pub weekly_required_daily_secs: u64,
    pub label_breakdown: Vec<LabelSummary>,
    pub entries: Vec<DailyEntryDto>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WeekDayPoint {
    pub study_day: String,
    pub short_label: String,
    pub day_offset_from_today: i32,
    pub net_secs: u64,
    pub gross_secs: u64,
    pub is_study_day: bool,
    pub is_today: bool,
    pub met_goal: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct WeeklyStatsView {
    pub range_label: String,
    pub is_current_week: bool,
    pub total_net_secs: u64,
    pub total_gross_secs: u64,
    pub avg_daily_net_secs: u64,
    pub efficiency_pct: f64,
    pub weekly_goal_secs: u64,
    pub goal_progress_pct: f64,
    pub remaining_secs: i64,
    pub remaining_study_days: u8,
    pub required_daily_secs: u64,
    pub daily_goal_secs: u64,
    pub days: Vec<WeekDayPoint>,
    pub label_breakdown: Vec<LabelSummary>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BestDayDto {
    pub study_day: String,
    pub display_label: String,
    pub net_secs: u64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MonthDayCell {
    pub day_num: u32,
    pub study_day: String,
    pub day_offset_from_today: i32,
    pub net_secs: u64,
    pub gross_secs: u64,
    pub intensity: u8,
    pub is_today: bool,
    pub met_goal: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MonthlyStatsView {
    pub month_label: String,
    pub is_current_month: bool,
    pub total_net_secs: u64,
    pub total_gross_secs: u64,
    pub avg_active_day_net_secs: u64,
    pub active_days: u32,
    pub days_met_goal: u32,
    pub best_day: Option<BestDayDto>,
    pub efficiency_pct: f64,
    pub leading_empty_slots: u8,
    pub days: Vec<MonthDayCell>,
    pub label_breakdown: Vec<LabelSummary>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct StatsPayload {
    pub period: String,
    pub offset: i32,
    pub config: StatsConfig,
    pub daily: Option<DailyStatsView>,
    pub weekly: Option<WeeklyStatsView>,
    pub monthly: Option<MonthlyStatsView>,
}

#[derive(Debug, Clone)]
struct ActiveSession {
    entry: StudyEntry,
    pause_started_at: Option<i64>,
    ticks_since_checkpoint: u64,
}

#[derive(Debug, Clone, Default)]
struct DayTotals {
    net_secs: u64,
    gross_secs: u64,
    break_secs: u64,
    pause_secs: u64,
    efficiency_pct: f64,
}

#[derive(Debug)]
pub struct StatsRuntime {
    store: StatsStore,
    file_path: PathBuf,
    active: Option<ActiveSession>,
    seq: u64,
    utc_offset_secs: Option<i32>,
}

impl StatsRuntime {
    pub fn load_or_create(config_dir: &Path) -> Self {
        let _ = fs::create_dir_all(config_dir);
        let file_path = config_dir.join(STATS_FILE_NAME);
        let store = match fs::read_to_string(&file_path) {
            Ok(raw) => serde_json::from_str::<StatsStore>(&raw)
                .map(|mut s| {
                    s.config = s.config.sanitized();
                    s
                })
                .unwrap_or_else(|e| {
                    eprintln!("Unable to parse {}: {e}. Starting with fresh stats.", file_path.display());
                    StatsStore::default()
                }),
            Err(_) => StatsStore::default(),
        };

        let runtime = Self {
            store,
            file_path,
            active: None,
            seq: 0,
            utc_offset_secs: None,
        };
        if !runtime.file_path.exists() {
            if let Err(e) = runtime.save_with_active() {
                eprintln!("Unable to create {}: {e:#}", runtime.file_path.display());
            }
        }
        runtime
    }

    #[cfg(test)]
    fn new_for_test(file_path: PathBuf, utc_offset_secs: i32) -> Self {
        Self {
            store: StatsStore::default(),
            file_path,
            active: None,
            seq: 0,
            utc_offset_secs: Some(utc_offset_secs),
        }
    }

    pub fn config(&self) -> &StatsConfig {
        &self.store.config
    }

    fn next_id(&mut self, prefix: &str, now_ts: i64) -> String {
        self.seq = self.seq.wrapping_add(1);
        format!("{prefix}-{now_ts}-{}", self.seq)
    }

    fn to_dt(&self, ts: i64) -> DateTime<FixedOffset> {
        match self.utc_offset_secs {
            Some(offset_secs) => {
                let offset = FixedOffset::east_opt(offset_secs)
                    .unwrap_or_else(|| FixedOffset::east_opt(0).unwrap());
                offset
                    .timestamp_opt(ts, 0)
                    .single()
                    .unwrap_or_else(|| offset.timestamp_opt(0, 0).single().unwrap())
            }
            None => Local
                .timestamp_opt(ts, 0)
                .single()
                .map(|d| d.fixed_offset())
                .unwrap_or_else(|| Local::now().fixed_offset()),
        }
    }

    fn study_day_for(&self, ts: i64) -> NaiveDate {
        let dt = self.to_dt(ts);
        let shifted = dt - ChronoDuration::hours(i64::from(self.store.config.day_rollover_hour));
        shifted.date_naive()
    }

    fn format_day(date: NaiveDate) -> String {
        date.format("%Y-%m-%d").to_string()
    }

    fn format_hhmm(&self, ts: i64) -> String {
        self.to_dt(ts).format("%H:%M").to_string()
    }

    fn start_active(&mut self, now_ts: i64, session_type: SessionType, label: &str) {
        let kind = EntryKind::from_session_type(session_type);
        let study_day = Self::format_day(self.study_day_for(now_ts));
        let id = self.next_id("s", now_ts);
        let entry_label = if kind == EntryKind::Focus {
            normalize_label(label)
        } else {
            default_label_for_kind(kind).to_string()
        };

        self.active = Some(ActiveSession {
            entry: StudyEntry {
                id,
                study_day,
                started_at: now_ts,
                ended_at: now_ts,
                kind,
                focus_secs: 0,
                break_secs: 0,
                pause_gaps_secs: Vec::new(),
                manual_gross_secs: 0,
                label: entry_label,
                completed: false,
            },
            pause_started_at: None,
            ticks_since_checkpoint: 0,
        });
    }

    fn finalize_active(&mut self, completed: bool, end_ts: i64) {
        let Some(mut active) = self.active.take() else {
            return;
        };
        if active.entry.focus_secs <= 0 && active.entry.break_secs <= 0 {
            return;
        }
        active.entry.completed = completed;
        if end_ts > active.entry.ended_at {
            active.entry.ended_at = end_ts;
        }
        self.store.entries.push(active.entry);
        if let Err(e) = self.save_with_active() {
            eprintln!("Failed to save stats: {e:#}");
        }
    }

    pub fn on_play(&mut self, now_ts: i64, session_type: SessionType, focus_label: &str) {
        let expected_kind = EntryKind::from_session_type(session_type);
        let expected_day = Self::format_day(self.study_day_for(now_ts));

        if let Some(active) = &mut self.active {
            if active.entry.kind == expected_kind {
                // Handle rollover while paused
                if active.entry.study_day != expected_day {
                    let prev_end = active.pause_started_at.unwrap_or(active.entry.ended_at);
                    self.finalize_active(false, prev_end);
                    self.start_active(now_ts, session_type, focus_label);
                    return;
                }
                if let Some(paused_at) = active.pause_started_at.take() {
                    let gap = (now_ts - paused_at).max(0) as u64;
                    if gap > 0 {
                        active.entry.pause_gaps_secs.push(gap);
                    }
                }
                if active.entry.kind == EntryKind::Focus {
                    active.entry.label = normalize_label(focus_label);
                }
                if let Err(e) = self.save_with_active() {
                    eprintln!("Failed to checkpoint stats on resume: {e:#}");
                }
                return;
            }
        }

        // Switching session types unexpectedly: flush any previous active session first
        self.finalize_active(false, now_ts);
        self.start_active(now_ts, session_type, focus_label);
    }

    pub fn on_pause(&mut self, now_ts: i64) {
        if let Some(active) = &mut self.active {
            if active.pause_started_at.is_none() {
                active.pause_started_at = Some(now_ts);
            }
            if active.entry.ended_at < now_ts {
                active.entry.ended_at = now_ts;
            }
        }
        if let Err(e) = self.save_with_active() {
            eprintln!("Failed to save stats on pause: {e:#}");
        }
    }

    pub fn on_interrupt(&mut self, now_ts: i64) {
        self.finalize_active(false, now_ts);
    }

    pub fn update_active_label(&mut self, label: &str) {
        if let Some(active) = &mut self.active {
            if active.entry.kind == EntryKind::Focus {
                active.entry.label = normalize_label(label);
            }
        }
    }

    pub fn on_tick(
        &mut self,
        now_ts: i64,
        prev: &Pomodoro,
        next: &Pomodoro,
        focus_label: &str,
    ) -> Option<GoalReachedNotice> {
        if prev.current_session.status != SessionStatus::Running {
            return None;
        }

        let session_type = prev.current_session.session_type;
        let expected_kind = EntryKind::from_session_type(session_type);

        // Ensure an active tracker exists (e.g., auto-started round or startup auto-start)
        let needs_new = match &self.active {
            Some(a) => a.entry.kind != expected_kind,
            None => true,
        };
        if needs_new {
            self.finalize_active(false, now_ts);
            self.start_active(now_ts.saturating_sub(1), session_type, focus_label);
        }

        // Split cleanly if this tick crossed the configured day rollover hour
        let tick_day = Self::format_day(self.study_day_for(now_ts));
        if let Some(active) = &self.active {
            if active.entry.study_day != tick_day {
                self.finalize_active(false, now_ts.saturating_sub(1));
                self.start_active(now_ts, session_type, focus_label);
            }
        }

        let mut should_checkpoint = false;
        if let Some(active) = &mut self.active {
            // If somehow paused state lingered while running, close that pause
            if let Some(paused_at) = active.pause_started_at.take() {
                let gap = (now_ts - paused_at).max(0) as u64;
                if gap > 0 {
                    active.entry.pause_gaps_secs.push(gap);
                }
            }
            match active.entry.kind {
                EntryKind::Focus => {
                    active.entry.focus_secs += 1;
                    active.entry.label = normalize_label(focus_label);
                }
                EntryKind::ShortBreak | EntryKind::LongBreak => {
                    active.entry.break_secs += 1;
                }
                EntryKind::ManualAdjustment => {}
            }
            active.entry.ended_at = active.entry.ended_at.max(now_ts);
            active.ticks_since_checkpoint += 1;
            if active.ticks_since_checkpoint >= CHECKPOINT_INTERVAL_TICKS {
                active.ticks_since_checkpoint = 0;
                should_checkpoint = true;
            }
        }

        let completed_round = next.current_session.session_type != prev.current_session.session_type
            || next.current_session.current_time == 0;

        if completed_round {
            self.finalize_active(true, now_ts);
            if next.current_session.status == SessionStatus::Running {
                self.start_active(now_ts, next.current_session.session_type, focus_label);
            }
        } else if should_checkpoint {
            if let Err(e) = self.save_with_active() {
                eprintln!("Failed to checkpoint stats: {e:#}");
            }
        }

        // Check daily net goal notification once per study day
        if session_type == SessionType::Focus && self.store.config.notify_on_daily_goal {
            let goal = self.store.config.daily_goal_secs;
            if goal > 0 {
                let today_str = Self::format_day(self.study_day_for(now_ts));
                if self.store.last_goal_notified_day.as_deref() != Some(today_str.as_str()) {
                    let totals = self.compute_day_totals(&today_str, now_ts);
                    if totals.net_secs >= goal {
                        self.store.last_goal_notified_day = Some(today_str);
                        if let Err(e) = self.save_with_active() {
                            eprintln!("Failed to persist goal notification marker: {e:#}");
                        }
                        return Some(GoalReachedNotice {
                            daily_goal_secs: goal,
                            net_secs: totals.net_secs,
                        });
                    }
                }
            }
        }

        None
    }

    pub fn flush(&self) {
        if let Err(e) = self.save_with_active() {
            eprintln!("Failed to flush stats: {e:#}");
        }
    }

    fn save_with_active(&self) -> Result<()> {
        let mut snapshot = self.store.clone();
        if let Some(active) = &self.active {
            if active.entry.focus_secs > 0 || active.entry.break_secs > 0 {
                snapshot.entries.push(active.entry.clone());
            }
        }
        write_store_atomic(&self.file_path, &snapshot)
    }

    fn day_entries_with_active(&self, study_day: &str, now_ts: i64) -> (Vec<StudyEntry>, Option<String>) {
        let mut list: Vec<StudyEntry> = self
            .store
            .entries
            .iter()
            .filter(|e| e.study_day == study_day)
            .cloned()
            .collect();

        let mut active_id = None;
        if let Some(active) = &self.active {
            if active.entry.study_day == study_day
                && (active.entry.focus_secs > 0 || active.entry.break_secs > 0)
            {
                let mut e = active.entry.clone();
                if let Some(paused_at) = active.pause_started_at {
                    let live_pause = (now_ts - paused_at).max(0) as u64;
                    if live_pause > 0 {
                        e.pause_gaps_secs.push(live_pause);
                    }
                }
                active_id = Some(e.id.clone());
                list.push(e);
            }
        }

        list.sort_by_key(|e| (e.started_at, e.ended_at));
        (list, active_id)
    }

    fn compute_day_totals(&self, study_day: &str, now_ts: i64) -> DayTotals {
        let (entries, _) = self.day_entries_with_active(study_day, now_ts);
        compute_totals_from_entries(&entries, self.store.config.max_pause_gap_secs)
    }

    pub fn update_config(&mut self, new_config: StatsConfig) -> Result<()> {
        self.store.config = new_config.sanitized();
        self.save_with_active()
    }

    pub fn add_manual_adjustment(
        &mut self,
        now_ts: i64,
        study_day: &str,
        delta_net_secs: i64,
        apply_to_gross: bool,
        label: &str,
        locale: Locale,
    ) -> Result<()> {
        if delta_net_secs == 0 {
            return Ok(());
        }
        // Validate YYYY-MM-DD format
        let _ = NaiveDate::parse_from_str(study_day, "%Y-%m-%d")
            .with_context(|| format!("invalid study_day: {study_day}"))?;

        let id = self.next_id("m", now_ts);
        let entry_label = {
            let trimmed = label.trim();
            if trimmed.is_empty() {
                locale.default_manual_label().to_string()
            } else {
                trimmed.to_string()
            }
        };

        self.store.entries.push(StudyEntry {
            id,
            study_day: study_day.to_string(),
            started_at: now_ts,
            ended_at: now_ts,
            kind: EntryKind::ManualAdjustment,
            focus_secs: delta_net_secs,
            break_secs: 0,
            pause_gaps_secs: Vec::new(),
            manual_gross_secs: if apply_to_gross { delta_net_secs } else { 0 },
            label: entry_label,
            completed: true,
        });
        self.save_with_active()
    }

    pub fn delete_entry(&mut self, entry_id: &str) -> Result<()> {
        self.store.entries.retain(|e| e.id != entry_id);
        self.save_with_active()
    }

    pub fn build_payload(
        &self,
        period: StatsPeriod,
        offset: i32,
        now_ts: i64,
        locale: Locale,
    ) -> StatsPayload {
        let clamped_offset = offset.min(0);
        match period {
            StatsPeriod::Daily => StatsPayload {
                period: period.as_str().to_string(),
                offset: clamped_offset,
                config: self.store.config.clone(),
                daily: Some(self.build_daily_view(clamped_offset, now_ts, locale)),
                weekly: None,
                monthly: None,
            },
            StatsPeriod::Weekly => StatsPayload {
                period: period.as_str().to_string(),
                offset: clamped_offset,
                config: self.store.config.clone(),
                daily: None,
                weekly: Some(self.build_weekly_view(clamped_offset, now_ts, locale)),
                monthly: None,
            },
            StatsPeriod::Monthly => StatsPayload {
                period: period.as_str().to_string(),
                offset: clamped_offset,
                config: self.store.config.clone(),
                daily: None,
                weekly: None,
                monthly: Some(self.build_monthly_view(clamped_offset, now_ts, locale)),
            },
        }
    }

    fn week_pace(
        &self,
        week_start: NaiveDate,
        today: NaiveDate,
        now_ts: i64,
    ) -> (u64, i64, u8, u64) {
        let mut weekly_net: u64 = 0;
        let mut remaining_study_days: u8 = 0;
        let week_end = week_start + ChronoDuration::days(6);

        for i in 0..7 {
            let day = week_start + ChronoDuration::days(i);
            let day_str = Self::format_day(day);
            let totals = self.compute_day_totals(&day_str, now_ts);
            weekly_net += totals.net_secs;

            let weekday_idx = day.weekday().num_days_from_monday() as usize;
            if day >= today && day <= week_end && self.store.config.study_days[weekday_idx] {
                remaining_study_days += 1;
            }
        }

        let remaining_secs = self.store.config.weekly_goal_secs as i64 - weekly_net as i64;
        let required_daily_secs = if remaining_secs <= 0 {
            0
        } else if remaining_study_days > 0 {
            (remaining_secs as u64 + u64::from(remaining_study_days) - 1)
                / u64::from(remaining_study_days)
        } else {
            remaining_secs as u64
        };

        (
            weekly_net,
            remaining_secs,
            remaining_study_days,
            required_daily_secs,
        )
    }

    pub fn build_daily_view(
        &self,
        offset_days: i32,
        now_ts: i64,
        locale: Locale,
    ) -> DailyStatsView {
        let today = self.study_day_for(now_ts);
        let target = today + ChronoDuration::days(i64::from(offset_days));
        let study_day = Self::format_day(target);
        let is_today = target == today;
        let day_month = locale.format_day_month(target);
        let display_label = if is_today {
            match locale {
                Locale::PtBr => format!("Hoje · {day_month}"),
                Locale::En => format!("Today · {day_month}"),
            }
        } else if target == today - ChronoDuration::days(1) {
            match locale {
                Locale::PtBr => format!("Ontem · {day_month}"),
                Locale::En => format!("Yesterday · {day_month}"),
            }
        } else {
            let wd = locale.short_weekday(target.weekday().num_days_from_monday() as usize);
            format!("{wd}, {day_month}")
        };

        let (raw_entries, active_id) = self.day_entries_with_active(&study_day, now_ts);
        let totals = compute_totals_from_entries(&raw_entries, self.store.config.max_pause_gap_secs);
        let daily_goal = self.store.config.daily_goal_secs;
        let goal_progress_pct = progress_pct(totals.net_secs, daily_goal);
        let goal_remaining_secs = daily_goal as i64 - totals.net_secs as i64;

        let week_start = target - ChronoDuration::days(i64::from(target.weekday().num_days_from_monday()));
        let (weekly_net_secs, _, weekly_remaining_study_days, weekly_required_daily_secs) =
            self.week_pace(week_start, today, now_ts);

        let label_breakdown = compute_label_breakdown(&raw_entries, self.store.config.max_pause_gap_secs);

        let entries: Vec<DailyEntryDto> = raw_entries
            .iter()
            .rev()
            .map(|e| {
                let pause_secs: u64 = e
                    .pause_gaps_secs
                    .iter()
                    .copied()
                    .filter(|p| *p <= self.store.config.max_pause_gap_secs)
                    .sum();
                let net_secs = e.focus_secs;
                let gross_secs = match e.kind {
                    EntryKind::ManualAdjustment => e.manual_gross_secs,
                    _ => e.focus_secs + e.break_secs + pause_secs as i64,
                };
                let is_active = active_id.as_deref() == Some(e.id.as_str());
                DailyEntryDto {
                    id: e.id.clone(),
                    kind: e.kind,
                    label: e.label.clone(),
                    start_time: self.format_hhmm(e.started_at),
                    end_time: self.format_hhmm(e.ended_at),
                    net_secs,
                    gross_secs,
                    pause_secs,
                    completed: e.completed,
                    can_delete: !is_active,
                }
            })
            .collect();

        DailyStatsView {
            study_day,
            display_label,
            is_today,
            net_secs: totals.net_secs,
            gross_secs: totals.gross_secs,
            break_secs: totals.break_secs,
            pause_secs: totals.pause_secs,
            efficiency_pct: totals.efficiency_pct,
            daily_goal_secs: daily_goal,
            goal_progress_pct,
            goal_remaining_secs,
            weekly_net_secs,
            weekly_goal_secs: self.store.config.weekly_goal_secs,
            weekly_remaining_study_days,
            weekly_required_daily_secs,
            label_breakdown,
            entries,
        }
    }

    pub fn build_weekly_view(
        &self,
        offset_weeks: i32,
        now_ts: i64,
        locale: Locale,
    ) -> WeeklyStatsView {
        let today = self.study_day_for(now_ts);
        let current_week_start =
            today - ChronoDuration::days(i64::from(today.weekday().num_days_from_monday()));
        let week_start = current_week_start + ChronoDuration::weeks(i64::from(offset_weeks));
        let week_end = week_start + ChronoDuration::days(6);
        let is_current_week = offset_weeks == 0;

        let range_label = if week_start.month() == week_end.month() {
            match locale {
                Locale::PtBr => format!(
                    "{:02}–{:02} {}",
                    week_start.day(),
                    week_end.day(),
                    locale.short_month(week_start.month())
                ),
                Locale::En => format!(
                    "{} {:02}–{:02}",
                    locale.short_month(week_start.month()),
                    week_start.day(),
                    week_end.day()
                ),
            }
        } else {
            format!(
                "{} – {}",
                locale.format_day_month(week_start),
                locale.format_day_month(week_end)
            )
        };

        let mut days = Vec::with_capacity(7);
        let mut all_entries = Vec::new();
        let mut total_net = 0u64;
        let mut total_gross = 0u64;
        let mut elapsed_study_days = 0u64;

        for i in 0..7usize {
            let day = week_start + ChronoDuration::days(i as i64);
            let day_str = Self::format_day(day);
            let (entries, _) = self.day_entries_with_active(&day_str, now_ts);
            let totals = compute_totals_from_entries(&entries, self.store.config.max_pause_gap_secs);
            all_entries.extend(entries);

            total_net += totals.net_secs;
            total_gross += totals.gross_secs;

            let is_study_day = self.store.config.study_days[i];
            if day <= today && (is_study_day || totals.net_secs > 0) {
                elapsed_study_days += 1;
            }

            let daily_goal = self.store.config.daily_goal_secs;
            days.push(WeekDayPoint {
                study_day: day_str,
                short_label: locale.short_weekday(i).to_string(),
                day_offset_from_today: (day - today).num_days() as i32,
                net_secs: totals.net_secs,
                gross_secs: totals.gross_secs,
                is_study_day,
                is_today: day == today,
                met_goal: daily_goal > 0 && totals.net_secs >= daily_goal,
            });
        }

        let avg_daily_net_secs = if elapsed_study_days > 0 {
            total_net / elapsed_study_days
        } else {
            0
        };
        let efficiency_pct = compute_efficiency(total_net, total_gross);
        let weekly_goal_secs = self.store.config.weekly_goal_secs;
        let goal_progress_pct = progress_pct(total_net, weekly_goal_secs);
        let (_, remaining_secs, remaining_study_days, required_daily_secs) =
            self.week_pace(week_start, today, now_ts);
        let label_breakdown =
            compute_label_breakdown(&all_entries, self.store.config.max_pause_gap_secs);

        WeeklyStatsView {
            range_label,
            is_current_week,
            total_net_secs: total_net,
            total_gross_secs: total_gross,
            avg_daily_net_secs,
            efficiency_pct,
            weekly_goal_secs,
            goal_progress_pct,
            remaining_secs,
            remaining_study_days,
            required_daily_secs,
            daily_goal_secs: self.store.config.daily_goal_secs,
            days,
            label_breakdown,
        }
    }

    pub fn build_monthly_view(
        &self,
        offset_months: i32,
        now_ts: i64,
        locale: Locale,
    ) -> MonthlyStatsView {
        let today = self.study_day_for(now_ts);
        let total_months = today.year() * 12 + (today.month0() as i32) + offset_months;
        let year = total_months.div_euclid(12);
        let month0 = total_months.rem_euclid(12) as u32;
        let first_day = NaiveDate::from_ymd_opt(year, month0 + 1, 1).unwrap_or(today);
        let next_month = if month0 == 11 {
            NaiveDate::from_ymd_opt(year + 1, 1, 1)
        } else {
            NaiveDate::from_ymd_opt(year, month0 + 2, 1)
        }
        .unwrap_or(first_day);
        let days_in_month = (next_month - first_day).num_days() as u32;
        let leading_empty_slots = first_day.weekday().num_days_from_monday() as u8;
        let month_label = format!("{} {}", locale.full_month(first_day.month()), first_day.year());
        let is_current_month = offset_months == 0;

        let mut cells = Vec::with_capacity(days_in_month as usize);
        let mut all_entries = Vec::new();
        let mut total_net = 0u64;
        let mut total_gross = 0u64;
        let mut active_days = 0u32;
        let mut days_met_goal = 0u32;
        let mut best_day: Option<BestDayDto> = None;
        let mut max_net = 0u64;

        let daily_goal = self.store.config.daily_goal_secs;

        for day_num in 1..=days_in_month {
            let day = NaiveDate::from_ymd_opt(year, month0 + 1, day_num).unwrap();
            let day_str = Self::format_day(day);
            let (entries, _) = self.day_entries_with_active(&day_str, now_ts);
            let totals = compute_totals_from_entries(&entries, self.store.config.max_pause_gap_secs);
            all_entries.extend(entries);

            total_net += totals.net_secs;
            total_gross += totals.gross_secs;
            if totals.net_secs > 0 {
                active_days += 1;
                if totals.net_secs > max_net {
                    max_net = totals.net_secs;
                    best_day = Some(BestDayDto {
                        study_day: day_str.clone(),
                        display_label: locale.format_day_month(day),
                        net_secs: totals.net_secs,
                    });
                }
            }
            let met_goal = daily_goal > 0 && totals.net_secs >= daily_goal;
            if met_goal {
                days_met_goal += 1;
            }

            cells.push(MonthDayCell {
                day_num,
                study_day: day_str,
                day_offset_from_today: (day - today).num_days() as i32,
                net_secs: totals.net_secs,
                gross_secs: totals.gross_secs,
                intensity: 0,
                is_today: day == today,
                met_goal,
            });
        }

        let reference = if daily_goal > 0 { daily_goal } else { max_net };
        for cell in &mut cells {
            cell.intensity = compute_intensity(cell.net_secs, reference);
        }

        let avg_active_day_net_secs = if active_days > 0 {
            total_net / u64::from(active_days)
        } else {
            0
        };
        let efficiency_pct = compute_efficiency(total_net, total_gross);
        let label_breakdown =
            compute_label_breakdown(&all_entries, self.store.config.max_pause_gap_secs);

        MonthlyStatsView {
            month_label,
            is_current_month,
            total_net_secs: total_net,
            total_gross_secs: total_gross,
            avg_active_day_net_secs,
            active_days,
            days_met_goal,
            best_day,
            efficiency_pct,
            leading_empty_slots,
            days: cells,
            label_breakdown,
        }
    }

    pub fn export_json(&self, path: &Path) -> Result<()> {
        let mut snapshot = self.store.clone();
        if let Some(active) = &self.active {
            if active.entry.focus_secs > 0 || active.entry.break_secs > 0 {
                snapshot.entries.push(active.entry.clone());
            }
        }
        let json = serde_json::to_string_pretty(&snapshot).context("serializing stats JSON")?;
        fs::write(path, json).with_context(|| format!("writing {}", path.display()))
    }

    pub fn export_csv(&self, path: &Path) -> Result<()> {
        let mut entries = self.store.entries.clone();
        if let Some(active) = &self.active {
            if active.entry.focus_secs > 0 || active.entry.break_secs > 0 {
                entries.push(active.entry.clone());
            }
        }
        entries.sort_by_key(|e| (e.started_at, e.ended_at));

        let mut out = String::from(
            "study_day,started_at,ended_at,kind,label,net_secs,gross_secs,break_secs,pause_secs,completed\n",
        );
        let max_gap = self.store.config.max_pause_gap_secs;
        for e in &entries {
            let pause_secs: u64 = e
                .pause_gaps_secs
                .iter()
                .copied()
                .filter(|p| *p <= max_gap)
                .sum();
            let gross_secs = match e.kind {
                EntryKind::ManualAdjustment => e.manual_gross_secs,
                _ => e.focus_secs + e.break_secs + pause_secs as i64,
            };
            out.push_str(&format!(
                "{},{},{},{},{},{},{},{},{},{}\n",
                csv_escape(&e.study_day),
                e.started_at,
                e.ended_at,
                e.kind.as_str(),
                csv_escape(&e.label),
                e.focus_secs,
                gross_secs,
                e.break_secs,
                pause_secs,
                e.completed
            ));
        }
        fs::write(path, out).with_context(|| format!("writing {}", path.display()))
    }

    pub fn import_json(&mut self, path: &Path, merge: bool) -> Result<usize> {
        let raw = fs::read_to_string(path).with_context(|| format!("reading {}", path.display()))?;
        let mut incoming: StatsStore =
            serde_json::from_str(&raw).with_context(|| format!("parsing {}", path.display()))?;
        incoming.config = incoming.config.sanitized();

        let imported_count = if merge {
            let mut existing_ids: std::collections::HashSet<String> =
                self.store.entries.iter().map(|e| e.id.clone()).collect();
            let mut added = 0usize;
            for entry in incoming.entries {
                if existing_ids.insert(entry.id.clone()) {
                    self.store.entries.push(entry);
                    added += 1;
                }
            }
            added
        } else {
            let count = incoming.entries.len();
            self.store = incoming;
            count
        };

        self.save_with_active()?;
        Ok(imported_count)
    }
}

fn compute_totals_from_entries(entries: &[StudyEntry], max_pause_gap_secs: u64) -> DayTotals {
    let mut focus_total: i64 = 0;
    let mut session_focus_total: i64 = 0;
    let mut break_total: i64 = 0;
    let mut manual_gross_total: i64 = 0;
    let mut pause_total: u64 = 0;

    let mut non_manual: Vec<&StudyEntry> = Vec::new();
    for entry in entries {
        focus_total += entry.focus_secs;
        break_total += entry.break_secs;
        if entry.kind.is_manual() {
            manual_gross_total += entry.manual_gross_secs;
        } else {
            session_focus_total += entry.focus_secs;
            for gap in &entry.pause_gaps_secs {
                if *gap <= max_pause_gap_secs {
                    pause_total += *gap;
                }
            }
            non_manual.push(entry);
        }
    }

    // Inter-block idle gaps (between consecutive non-manual blocks on the same day)
    non_manual.sort_by_key(|e| (e.started_at, e.ended_at));
    for pair in non_manual.windows(2) {
        let gap = pair[1].started_at.saturating_sub(pair[0].ended_at);
        if gap > 0 {
            let gap_u64 = gap as u64;
            if gap_u64 <= max_pause_gap_secs {
                pause_total += gap_u64;
            }
        }
    }

    let net_secs = focus_total.max(0) as u64;
    let break_secs = break_total.max(0) as u64;
    let gross_secs = (session_focus_total + break_total + pause_total as i64 + manual_gross_total)
        .max(0) as u64;
    let efficiency_pct = compute_efficiency(net_secs, gross_secs);

    DayTotals {
        net_secs,
        gross_secs,
        break_secs,
        pause_secs: pause_total,
        efficiency_pct,
    }
}

fn compute_label_breakdown(entries: &[StudyEntry], max_pause_gap_secs: u64) -> Vec<LabelSummary> {
    let mut map: BTreeMap<String, (i64, i64)> = BTreeMap::new();
    for e in entries {
        if e.focus_secs == 0 {
            continue;
        }
        let key = normalize_label(&e.label);
        let pause_secs: i64 = e
            .pause_gaps_secs
            .iter()
            .copied()
            .filter(|p| *p <= max_pause_gap_secs)
            .sum::<u64>() as i64;
        let gross_delta = match e.kind {
            EntryKind::ManualAdjustment => e.manual_gross_secs,
            _ => e.focus_secs + pause_secs,
        };
        let slot = map.entry(key).or_insert((0, 0));
        slot.0 += e.focus_secs;
        slot.1 += gross_delta;
    }

    let total_positive_net: u64 = map
        .values()
        .map(|(n, _)| (*n).max(0) as u64)
        .sum();

    let mut out: Vec<LabelSummary> = map
        .into_iter()
        .filter_map(|(label, (net, gross))| {
            if net <= 0 {
                return None;
            }
            let net_u = net as u64;
            let gross_u = gross.max(0) as u64;
            let share_pct = if total_positive_net > 0 {
                (net_u as f64 / total_positive_net as f64) * 100.0
            } else {
                0.0
            };
            Some(LabelSummary {
                label,
                net_secs: net_u,
                gross_secs: gross_u,
                share_pct,
            })
        })
        .collect();

    out.sort_by(|a, b| b.net_secs.cmp(&a.net_secs).then_with(|| a.label.cmp(&b.label)));
    out
}

fn compute_efficiency(net_secs: u64, gross_secs: u64) -> f64 {
    if gross_secs == 0 {
        0.0
    } else {
        ((net_secs as f64 / gross_secs as f64) * 100.0).clamp(0.0, 100.0)
    }
}

fn progress_pct(net_secs: u64, goal_secs: u64) -> f64 {
    if goal_secs == 0 {
        0.0
    } else {
        ((net_secs as f64 / goal_secs as f64) * 100.0).min(100.0)
    }
}

fn compute_intensity(net_secs: u64, reference_secs: u64) -> u8 {
    if net_secs == 0 {
        return 0;
    }
    if reference_secs == 0 {
        return 2;
    }
    let ratio = net_secs as f64 / reference_secs as f64;
    if ratio < 0.25 {
        1
    } else if ratio < 0.50 {
        2
    } else if ratio < 1.0 {
        3
    } else {
        4
    }
}

fn normalize_label(label: &str) -> String {
    let trimmed = label.trim();
    if trimmed.is_empty() {
        "Focus".to_string()
    } else {
        trimmed.to_string()
    }
}

fn default_label_for_kind(kind: EntryKind) -> &'static str {
    match kind {
        EntryKind::Focus => "Focus",
        EntryKind::ShortBreak => "Short break",
        EntryKind::LongBreak => "Long break",
        EntryKind::ManualAdjustment => "Manual adjustment",
    }
}

fn csv_escape(field: &str) -> String {
    if field.contains([',', '"', '\n', '\r']) {
        format!("\"{}\"", field.replace('"', "\"\""))
    } else {
        field.to_string()
    }
}

fn write_store_atomic(path: &Path, store: &StatsStore) -> Result<()> {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)
            .with_context(|| format!("creating {}", parent.display()))?;
    }
    let tmp_path = path.with_extension("json.tmp");
    let json = serde_json::to_string_pretty(store).context("serializing stats store")?;
    fs::write(&tmp_path, json).with_context(|| format!("writing {}", tmp_path.display()))?;
    fs::rename(&tmp_path, path)
        .with_context(|| format!("renaming {} to {}", tmp_path.display(), path.display()))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::pomodoro::{self, Config as PomConfig};

    fn make_pomodoro(focus_duration: u16, short_break_duration: u16) -> Pomodoro {
        Pomodoro {
            config: PomConfig {
                focus_duration,
                short_break_duration,
                long_break_duration: 600,
                max_focus_rounds: 4,
                auto_start_short_break_timer: false,
                auto_start_long_break_timer: false,
                auto_start_focus_timer: false,
            },
            current_session: pomodoro::Session {
                current_time: 0,
                label: None,
                session_type: SessionType::Focus,
                status: SessionStatus::NotStarted,
            },
            current_work_round_number: 1,
        }
    }

    fn utc_ts(y: i32, m: u32, d: u32, hh: u32, mm: u32, ss: u32) -> i64 {
        NaiveDate::from_ymd_opt(y, m, d)
            .unwrap()
            .and_hms_opt(hh, mm, ss)
            .unwrap()
            .and_utc()
            .timestamp()
    }

    #[test]
    fn completed_and_partial_focus_track_net_and_gross() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let t0 = utc_ts(2026, 12, 30, 9, 0, 0);

        // Run a 10-second focus block to completion
        let mut p = pomodoro::play(&make_pomodoro(10, 5));
        rt.on_play(t0, SessionType::Focus, "Constitutional Law");
        for i in 1..=10 {
            let next = pomodoro::tick(&p);
            rt.on_tick(t0 + i, &p, &next, "Constitutional Law");
            p = next;
        }
        assert_eq!(rt.store.entries.len(), 1);
        assert!(rt.store.entries[0].completed);
        assert_eq!(rt.store.entries[0].focus_secs, 10);

        // Start a 5-second short break and finish it
        p = pomodoro::play(&p);
        rt.on_play(t0 + 15, SessionType::ShortBreak, "");
        for i in 1..=5 {
            let next = pomodoro::tick(&p);
            rt.on_tick(t0 + 15 + i, &p, &next, "");
            p = next;
        }

        // Start another focus block and interrupt after 4 seconds
        p = pomodoro::play(&p);
        rt.on_play(t0 + 25, SessionType::Focus, "Admin Law");
        for i in 1..=4 {
            let next = pomodoro::tick(&p);
            rt.on_tick(t0 + 25 + i, &p, &next, "Admin Law");
            p = next;
        }
        rt.on_interrupt(t0 + 29);

        let daily = rt.build_daily_view(0, t0 + 29, Locale::En);
        assert_eq!(daily.net_secs, 14);
        assert_eq!(daily.break_secs, 5);
        // Inter-block gaps: (15 - 10) = 5s and (25 - 20) = 5s => 10s
        assert_eq!(daily.pause_secs, 10);
        assert_eq!(daily.gross_secs, 14 + 5 + 10);
        assert_eq!(daily.entries.len(), 3);
    }

    #[test]
    fn pause_and_inter_block_gaps_respect_threshold_dynamically() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let t0 = utc_ts(2026, 12, 30, 10, 0, 0);

        // Entry 1: 25m focus with one 5m explicit pause and one 45m explicit pause
        rt.store.entries.push(StudyEntry {
            id: "a".into(),
            study_day: "2026-12-30".into(),
            started_at: t0,
            ended_at: t0 + 1500,
            kind: EntryKind::Focus,
            focus_secs: 1500,
            break_secs: 0,
            pause_gaps_secs: vec![300, 2700],
            manual_gross_secs: 0,
            label: "Math".into(),
            completed: true,
        });
        // Entry 2: starts 10m after entry 1 ended (qualifies under 30m limit)
        rt.store.entries.push(StudyEntry {
            id: "b".into(),
            study_day: "2026-12-30".into(),
            started_at: t0 + 2100,
            ended_at: t0 + 3600,
            kind: EntryKind::Focus,
            focus_secs: 1500,
            break_secs: 0,
            pause_gaps_secs: vec![],
            manual_gross_secs: 0,
            label: "Math".into(),
            completed: true,
        });
        // Entry 3: starts 60m after entry 2 ended (exceeds 30m limit -> discarded!)
        rt.store.entries.push(StudyEntry {
            id: "c".into(),
            study_day: "2026-12-30".into(),
            started_at: t0 + 7200,
            ended_at: t0 + 8700,
            kind: EntryKind::Focus,
            focus_secs: 1500,
            break_secs: 0,
            pause_gaps_secs: vec![],
            manual_gross_secs: 0,
            label: "Portuguese".into(),
            completed: true,
        });

        // Default max_pause_gap_secs = 1800 (30m)
        let daily_30 = rt.build_daily_view(0, t0 + 8700, Locale::En);
        assert_eq!(daily_30.net_secs, 4500);
        assert_eq!(daily_30.pause_secs, 300 + 600); // 45m explicit & 60m inter-block discarded
        assert_eq!(daily_30.gross_secs, 5400);

        // Increase threshold to 60m (3600s) -> both 45m pause & 60m gap now count!
        let mut cfg = rt.config().clone();
        cfg.max_pause_gap_secs = 3600;
        rt.update_config(cfg).unwrap();
        let daily_60 = rt.build_daily_view(0, t0 + 8700, Locale::En);
        assert_eq!(daily_60.net_secs, 4500);
        assert_eq!(daily_60.pause_secs, 300 + 2700 + 600 + 3600);
        assert_eq!(daily_60.gross_secs, 4500 + 300 + 2700 + 600 + 3600);
    }

    #[test]
    fn day_rollover_splits_session_crossing_boundary() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let mut cfg = rt.config().clone();
        cfg.day_rollover_hour = 3; // Day rolls over at 03:00
        cfg.notify_on_daily_goal = false;
        rt.update_config(cfg).unwrap();

        // Start at 02:59:58 on Dec 31 (belongs to study day Dec 30!)
        let t_start = utc_ts(2026, 12, 31, 2, 59, 58);
        let mut p = pomodoro::play(&make_pomodoro(10, 5));
        rt.on_play(t_start, SessionType::Focus, "Late Night");

        for i in 1..=5 {
            let next = pomodoro::tick(&p);
            rt.on_tick(t_start + i, &p, &next, "Late Night");
            p = next;
        }
        rt.on_interrupt(t_start + 5);

        let dec30 = rt.compute_day_totals("2026-12-30", t_start + 5);
        let dec31 = rt.compute_day_totals("2026-12-31", t_start + 5);
        assert_eq!(dec30.net_secs, 1); // tick at 02:59:59
        assert_eq!(dec31.net_secs, 4); // ticks at 03:00:00..=03:00:03
    }

    #[test]
    fn manual_adjustment_and_delete_entry() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let now = utc_ts(2026, 12, 30, 12, 0, 0);

        // +30m to both Net & Gross
        rt.add_manual_adjustment(now, "2026-12-30", 1800, true, "Reading PDF", Locale::En)
            .unwrap();
        // +15m to Net only
        rt.add_manual_adjustment(now + 10, "2026-12-30", 900, false, "Bonus review", Locale::En)
            .unwrap();

        let d = rt.build_daily_view(0, now + 20, Locale::En);
        assert_eq!(d.net_secs, 2700);
        assert_eq!(d.gross_secs, 1800);
        assert_eq!(d.efficiency_pct, 100.0);

        // -60m clamps safely to 0
        rt.add_manual_adjustment(now + 20, "2026-12-30", -3600, true, "Undo", Locale::En)
            .unwrap();
        let d2 = rt.build_daily_view(0, now + 30, Locale::En);
        assert_eq!(d2.net_secs, 0);
        assert_eq!(d2.gross_secs, 0);

        // Delete the undo entry -> totals recover
        let undo_id = d2.entries[0].id.clone();
        rt.delete_entry(&undo_id).unwrap();
        let d3 = rt.build_daily_view(0, now + 30, Locale::En);
        assert_eq!(d3.net_secs, 2700);
        assert_eq!(d3.gross_secs, 1800);
    }

    #[test]
    fn weekly_pace_respects_rest_days() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let mut cfg = rt.config().clone();
        cfg.weekly_goal_secs = 12 * 3600; // 12h
        cfg.study_days = [true, true, true, true, true, true, false]; // Sunday off
        rt.update_config(cfg).unwrap();

        // Wednesday 2026-12-30: remaining study days = Wed, Thu, Fri, Sat = 4 days
        let wed = utc_ts(2026, 12, 30, 12, 0, 0);
        let w = rt.build_weekly_view(0, wed, Locale::En);
        assert_eq!(w.remaining_study_days, 4);
        assert_eq!(w.required_daily_secs, 3 * 3600);
        assert!(!w.days[6].is_study_day);
    }

    #[test]
    fn daily_goal_notification_fires_once_per_day() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let mut cfg = rt.config().clone();
        cfg.daily_goal_secs = 3;
        cfg.notify_on_daily_goal = true;
        rt.update_config(cfg).unwrap();

        let t0 = utc_ts(2026, 12, 30, 9, 0, 0);
        let mut p = pomodoro::play(&make_pomodoro(10, 5));
        rt.on_play(t0, SessionType::Focus, "Goal test");

        let mut fired = 0;
        for i in 1..=6 {
            let next = pomodoro::tick(&p);
            if rt.on_tick(t0 + i, &p, &next, "Goal test").is_some() {
                fired += 1;
            }
            p = next;
        }
        assert_eq!(fired, 1);
    }

    #[test]
    fn export_and_import_round_trip() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let now = utc_ts(2026, 12, 30, 15, 0, 0);
        rt.add_manual_adjustment(now, "2026-12-30", 1200, true, "Law, Part \"A\"", Locale::En)
            .unwrap();

        let json_path = dir.path().join("backup.json");
        let csv_path = dir.path().join("backup.csv");
        rt.export_json(&json_path).unwrap();
        rt.export_csv(&csv_path).unwrap();

        let csv_text = fs::read_to_string(&csv_path).unwrap();
        assert!(csv_text.contains("\"Law, Part \"\"A\"\"\""));

        // Merge into a fresh runtime imports 1 entry; merging again imports 0 (deduped by id)
        let mut rt2 = StatsRuntime::new_for_test(dir.path().join("stats2.json"), 0);
        assert_eq!(rt2.import_json(&json_path, true).unwrap(), 1);
        assert_eq!(rt2.import_json(&json_path, true).unwrap(), 0);
        assert_eq!(rt2.store.entries.len(), 1);
    }

    #[test]
    fn label_breakdown_and_monthly_heatmap() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let now = utc_ts(2026, 12, 30, 14, 0, 0);
        rt.add_manual_adjustment(now, "2026-12-28", 3600, true, "Math", Locale::En)
            .unwrap();
        rt.add_manual_adjustment(now, "2026-12-30", 4 * 3600, true, "Law", Locale::En)
            .unwrap();
        rt.add_manual_adjustment(now, "2026-12-30", 2 * 3600, true, "Math", Locale::En)
            .unwrap();

        let m = rt.build_monthly_view(0, now, Locale::En);
        assert_eq!(m.month_label, "December 2026");
        assert_eq!(m.active_days, 2);
        assert_eq!(m.days_met_goal, 1);
        assert_eq!(m.total_net_secs, 7 * 3600);
        assert_eq!(m.best_day.as_ref().unwrap().study_day, "2026-12-30");
        assert_eq!(m.days[29].day_offset_from_today, 0);
        assert_eq!(m.days[29].intensity, 4);
        assert_eq!(m.label_breakdown[0].label, "Law");
        assert_eq!(m.label_breakdown[1].label, "Math");
    }

    #[test]
    fn pt_br_locale_formats_dates_and_labels() {
        let dir = tempfile::tempdir().unwrap();
        let mut rt = StatsRuntime::new_for_test(dir.path().join("stats.json"), 0);
        let wed = utc_ts(2026, 12, 30, 14, 0, 0);

        rt.add_manual_adjustment(wed, "2026-12-30", 1800, true, "", Locale::PtBr)
            .unwrap();

        let d_today = rt.build_daily_view(0, wed, Locale::PtBr);
        let d_yest = rt.build_daily_view(-1, wed, Locale::PtBr);
        let d_prev = rt.build_daily_view(-2, wed, Locale::PtBr);
        let w = rt.build_weekly_view(0, wed, Locale::PtBr);
        let m = rt.build_monthly_view(0, wed, Locale::PtBr);

        assert_eq!(d_today.display_label, "Hoje · 30 Dez");
        assert_eq!(d_yest.display_label, "Ontem · 29 Dez");
        assert_eq!(d_prev.display_label, "Seg, 28 Dez");
        assert_eq!(d_today.entries[0].label, "Ajuste manual");
        assert_eq!(w.range_label, "28 Dez – 03 Jan");
        assert_eq!(w.days[0].short_label, "Seg");
        assert_eq!(w.days[6].short_label, "Dom");
        assert_eq!(m.month_label, "Dezembro 2026");
        assert_eq!(m.best_day.as_ref().unwrap().display_label, "30 Dez");
        assert_eq!(Locale::from_str_lossy("en"), Locale::En);
        assert_eq!(Locale::from_str_lossy("en-US"), Locale::En);
        assert_eq!(Locale::from_str_lossy("pt-BR"), Locale::PtBr);
        assert_eq!(Locale::from_str_lossy("unknown"), Locale::PtBr);
    }
}
