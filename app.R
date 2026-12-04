## app.R -- High Lonesome 100 lottery design dashboard
##
## Lets Caleb (the RD) explore how different ticket-weighting formulas,
## automatic-entry guarantee rules, and applicant-pool growth assumptions
## would change who gets drawn into the race. See ANALYSIS_LOG.md for the
## narrative write-up this dashboard is meant to make interactively
## explorable, and CLAUDE.md for the domain facts (what each column means,
## how the formula works today, etc).

library(shiny)
library(dplyr)
library(tibble)
library(DT)
library(bslib)
library(ggplot2)
library(shinyjs)
library(markdown)
library(memoise)  # Only for Monte Carlo memoization
library(digest)   # Only for Monte Carlo memoization

# lottery_projection.R holds the multi-year projection engine (the "Run
# multi-year projection" feature below) and the shared build_ticket_formula()
# used both there and in this file's single-year odds tables, so the
# formula-family selector drives both consistently instead of risking two
# separate implementations drifting apart. See that file's header comment
# for the model's assumptions and known simplifications.
source("lottery_projection.R")

# Function: Odds calculation (weighted draw without replacement).
# Mean-field recursion: at each draw, P(i picked | i still in) ~= t_i / E[tickets remaining].
# Sum of the returned odds equals n_picks. Matches Monte Carlo to ~0.003 on pools this size
# and is the same algorithm the lottery site uses for its published odds.
# (Verified against ANALYSIS_LOG.md's documented fix: this already uses
# `survivors * (1 - tickets/total_tix)`, i.e. survival is NOT double-counted,
# so the September 2026 bug described in the log is not present here.)
calc_lottery_odds <- function(tickets, n_picks) {
  if (length(tickets) == 0 || n_picks <= 0) return(numeric(0))
  survivors <- rep(1, length(tickets))   # P(i not yet drawn)
  for (draw in seq_len(n_picks)) {
    total_tix <- sum(tickets * survivors)
    if (total_tix == 0) break
    survivors <- survivors * (1 - tickets / total_tix)
  }
  1 - survivors
}

# Function: Simulate one draw (Monte Carlo)
simulate_draw <- function(tickets, n_picks) {
  selected <- integer(0)
  remaining <- seq_along(tickets)
  remaining_tickets <- tickets
  for (i in seq_len(n_picks)) {
    if (length(remaining) == 0) break
    # When exactly one candidate is left, `remaining` is a length-1
    # NUMERIC vector -- and R's sample(x, ...) treats a length-1 numeric x
    # as "draw from 1:x", not "this one candidate", regardless of `prob`.
    # That mismatch (prob has length 1; sample() expects length `x`) is
    # exactly what throws "incorrect number of probabilities". Since
    # there's only one candidate anyway, just take it directly.
    if (length(remaining) == 1) {
      pick <- remaining
    } else {
      probs <- remaining_tickets / sum(remaining_tickets)
      pick <- sample(remaining, 1, prob = probs)
    }
    selected <- c(selected, pick)
    remaining_tickets <- remaining_tickets[remaining != pick]
    remaining <- remaining[remaining != pick]
  }
  selected
}

# Function: Monte Carlo odds over many simulations
simulate_odds <- function(tickets, n_picks, n_sim = 100000) {
  counts <- numeric(length(tickets))
  for (i in seq_len(n_sim)) {
    picks <- simulate_draw(tickets, n_picks)
    counts[picks] <- counts[picks] + 1
  }
  counts / n_sim
}

# derive_k_from_finishes(): converts a RAW finish count into the lottery's
# "weighted finishes" (k) ticket bonus, GENERALIZING the piecewise rule
# Garret confirmed is deliberate (not a bug): k ramps up for a while, then
# DROPS BACK DOWN to a floor once you pass that ramp -- so a 10-time
# finisher (think Hardrock 100's near-guaranteed veterans) never earns more
# lifetime benefit than someone who has finished exactly `ramp` times.
# Today's production rule is ramp = 3, floor = 0.5, step 0.5/finish (0/1/2/3
# finishes -> k = 0/.5/1/1.5, then 4+ finishes drops back to k = 0.5):
#
#   k(finishes) = step * min(finishes, ramp),  if finishes <= ramp
#   k(finishes) = floor,                        if finishes >  ramp
#
# `step` is k_cap / ramp -- the per-finish increment needed to reach the cap
# exactly at `ramp` finishes. `k_cap` defaults to NULL, meaning "reproduce
# today's rule" (k_cap <- 0.5 * ramp, giving step = 0.5, exactly like before
# this parameter existed) -- so any caller that doesn't pass k_cap
# explicitly behaves exactly as before.
#
# 2026-10-13 (Max Boost slider): added the `k_cap` parameter so the cap
# itself can be made adjustable (via a "Max finish-bonus boost
# (multiplier)" slider) instead of the hardcoded cap derived from
# ramp/0.5. garret_k_cap() below computes this cap for "current" (the only
# family that still uses this ramp/floor/cap mechanic -- "boost" reads k
# directly off derive_k_boosted() instead, see its header comment). See
# ANALYSIS_LOG.md's 2026-10-13 entries for the derivation.
#
# The `ramp`/`floor` defaults below reproduce today's exact rule, so any
# caller that doesn't pass them explicitly (or the sidebar's k_ramp/k_floor
# sliders, when left at their defaults) behaves exactly as before. See the
# sidebar's "Finish-Bonus Ramp (k)" section and output$kRampPlot for the
# interactive version of this.
#
# Needed for the 2023-2025 data files, which carry a raw Previous_Finishes
# count directly. The 2026 export does NOT carry a raw count at all -- it
# supplies an already-k-mapped value under a column literally named
# Weighted_Finishes, lossy above 3 finishes (it can't tell a 1-time
# finisher from a 10-time finisher apart, both show 0.5 under today's
# rule) -- see reconstruct_2026_raw_finishes() below for how base_data()
# recovers an approximate raw count for 2026 so this slider still does
# something on that year's data. (Mixing up which column is raw vs.
# already-mapped, by always expecting a raw Previous_Finishes column, is
# what used to make selecting "2026" in the Data Year dropdown crash the
# app outright.)
derive_k_from_finishes <- function(previous_finishes, ramp = 3, floor_val = 0.5, k_cap = NULL) {
  ramp <- as.numeric(ramp)
  floor_val <- as.numeric(floor_val)
  if (is.null(k_cap)) k_cap <- 0.5 * ramp  # reproduce today's rule exactly
  k_cap <- as.numeric(k_cap)
  step <- k_cap / ramp
  ifelse(previous_finishes <= ramp,
         step * pmin(previous_finishes, ramp),
         floor_val)
}

# garret_k_cap(): turns the "Max finish-bonus boost (multiplier)" slider's
# intuitive unit (e.g. 2.83x) into the exponent unit derive_k_from_finishes()
# actually needs, for "current": exp_val ^ (n + k + 1) + ... -- k is an
# EXPONENT, sharing the same base as n (the "Exponent / Base" slider,
# `exp_val`, production default 2), so the cap in k's own (exponent) units
# is log_{exp_val}(max_boost). Only ever called for "current" now --
# "boost" replaced its own ramp/cap mechanic entirely with
# derive_k_boosted() below (2026-11-02, per Garret's "simplify the
# finish-bonus ramp" feedback: direct per-finish-count bonuses instead of a
# ramp/floor/cap to convert).
garret_k_cap <- function(max_boost, exp_val = 2) {
  log(as.numeric(max_boost), base = as.numeric(exp_val))
}

# derive_k_boosted(): "Boosted" family's finish bonus (k), 2026-11-02
# simplification of the old ramp/floor/cap mechanic. Garret wants this
# asked for directly, per finish count, rather than computed from a ramp
# shape: a flat lookup of 0 finishes -> 0, 1 finish -> `bonus_1` (default
# 1, i.e. 1+k=2, doubling tickets), 2 finishes -> `bonus_2` (default 0.5,
# +50%), 3+ finishes -> `bonus_3plus` (default 0.1, +10%) -- deliberately
# NOT monotonic in finishes (1 finish is worth MORE than 2+), per Garret's
# explicit defaults, unlike "current"'s ramp-up-then-floor shape.
derive_k_boosted <- function(finishes, bonus_1 = 1, bonus_2 = 0.5, bonus_3plus = 0.1) {
  finishes <- as.numeric(finishes)
  ifelse(finishes <= 0, 0,
         ifelse(finishes == 1, as.numeric(bonus_1),
                ifelse(finishes == 2, as.numeric(bonus_2), as.numeric(bonus_3plus))))
}

# reconstruct_2026_raw_finishes(): recovers an approximate RAW lifetime
# finish count for 2026 applicants, who only carry the already-k-mapped
# Weighted_Finishes column (see derive_k_from_finishes() above and
# ANALYSIS_LOG.md's 2026-10-13 entry for the full writeup of this
# investigation).
#
# Under TODAY'S rule, Weighted_Finishes == 0, 1, and 1.5 are unambiguous --
# they can only come from exactly 0, 2, or 3 raw finishes respectively. But
# Weighted_Finishes == 0.5 is ambiguous: it's the floor value, so it's worn
# by BOTH genuine 1-time finishers AND every 4+-time veteran alike -- today's
# rule hides the very distinction a wider ramp needs to see. To unmask the
# real veterans in that bucket, this joins to lottery_panel.csv (by
# runner_id) and counts each person's lifetime race finishes actually
# observed within the panel (ran == TRUE & result == "finished", strictly
# before 2026).
#
# IMPORTANT, and the reason this is a *reconstruction* and not a second
# source of truth: we checked this against the OTHER candidate panel
# column, panel_prior_wins, and rejected it. panel_prior_wins tracks (to
# within pre-panel-history noise) how many times someone was ever SELECTED
# into the race (status drawn/preselect) -- not how many times they
# actually FINISHED it. Those are materially different: ~30% of people who
# start the race don't finish, and some selected people never start at
# all, so panel_prior_wins systematically overstates true finishes and
# would credit non-finishers as if they were veterans -- exactly backwards
# for a formula whose whole point is capping veteran benefit based on
# actually finishing. The panel's own `ran`/`result` fields (true finishes,
# computed here) line up with Weighted_Finishes almost perfectly (verified
# against 2026HLdata.csv: every unambiguous Weighted_Finishes bucket's
# panel-observed finish count is <= the bucket's implied raw count, with
# the small gap fully explained by pre-2020 finishes the panel can't see),
# while panel_prior_wins does not. So: raw finishes, not panel_prior_wins,
# is what feeds the k() ramp here.
#
# Because this only matters to disambiguate the 0.5 bucket, and anyone
# reconstructed as 4+ there still lands on the floor under today's
# defaults (ramp = 3) exactly like Weighted_Finishes == 0.5 always did,
# this reconstruction is exact-reproducing regardless of any uncertainty
# left in distinguishing e.g. a 4-time from a 5-time finisher.
reconstruct_2026_raw_finishes <- function(weighted_finishes, runner_id,
                                           panel_path = "lottery_panel.csv") {
  # Whatever Weighted_Finishes unambiguously implies under today's rule;
  # the 0.5 bucket defaults to "1" (the modal case -- see ANALYSIS_LOG.md)
  # unless the panel join below finds evidence of a real 4+-time veteran.
  implied <- dplyr::case_when(
    weighted_finishes == 0   ~ 0,
    weighted_finishes == 1   ~ 2,
    weighted_finishes == 1.5 ~ 3,
    weighted_finishes == 0.5 ~ 1,
    TRUE ~ NA_real_
  )

  panel <- tryCatch(read.csv(panel_path, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(panel) || !all(c("year", "runner_id", "ran", "result") %in% names(panel))) {
    return(implied)  # degrade gracefully if the panel file is missing/malformed
  }

  true_finishes <- panel %>%
    dplyr::filter(year < 2026, ran == TRUE, result == "finished") %>%
    dplyr::count(runner_id, name = "n_finishes")
  lookup <- setNames(true_finishes$n_finishes, true_finishes$runner_id)
  panel_true <- unname(lookup[runner_id])
  panel_true[is.na(panel_true)] <- 0

  ifelse(weighted_finishes == 0.5 & panel_true >= 4, panel_true, implied)
}

# apply_service_toggles(): the sidebar's "Drop trailwork (keep
# volunteering)" checkbox only makes sense as a decision about which raw
# point totals feed INTO the formula, so it's applied here, once, rather
# than separately in every place that needs a service total.
#
# For "current", this returns exactly `volunteer + trailwork` (the raw
# point sum, unchanged) -- this function's return value is always just "the
# `s` argument whatever formula_fn(n, k, s) expects".
#
# For "boost" (2026-11-02 "boosts" redesign -- see lottery_projection.R's
# header comment), the raw points are rescaled AND CAPPED before summing,
# so v and t each land in the same bounded "0 to a few" units as k:
#   - volunteering: min(this year x per-shift value, per-year cap) + banked prior years, held to a lifetime cap
#   - trailwork:    min(hours x per-hour value, t_cap), this year only
# Volunteering used to be left deliberately uncapped ("sky high") under the
# old "garret_decoupled" family this replaces; the new boosts design caps
# both v and t for the same reason it caps k -- so every term reads as a
# bounded percentage, not an open-ended exponent. Doing the rescale here
# (rather than inside build_ticket_formula()) means build_ticket_formula()'s
# "boost" case can stay a plain `exp_val^n * (1+k+s)`, identical in shape to
# how every other family already consumes `s` -- no second/parallel
# calculation path, just a family-aware version of the one function that
# already turns raw volunteer/trailwork points into "the thing the formula
# adds".
#
# 2026-12-02 (Caleb's counter-proposal): the "boost" controls are now in
# the units Garret and Caleb actually write their rules in, not "points per
# +1" scales:
#   - v_per_shift: boost per volunteer shift (1 data point = 1 shift).
#     Garret 0.25; Caleb/David's category table 0.10-0.15 base (median
#     0.125; the add-ons for long/overnight/critical shifts aren't in our
#     data, so a single average per-shift value stands in for the table).
#   - v_year_cap: most volunteer boost earnable in ONE year (both proposals:
#     1 -- Garret's "4 shifts x 0.25", Caleb's "max 1 per year").
#   - v_cap: lifetime cap on the accumulated volunteer boost (neither email
#     names one; 10 on the slider = effectively none).
#   - v_prior: volunteer boost already banked in EARLIER years (each year
#     already capped at v_year_cap -- see prior_volunteer_boost()), added
#     before the lifetime cap. 0 = single-year only.
#   - t_per_hour: boost per trailwork HOUR. The data's
#     Extra_Trailwork_Points are 8-hour days (2026 values are multiples of
#     1/16-1/32, e.g. 0.5625 = 4.5 h, 2.09375 = 16.75 h), so hours =
#     points * 8. Caleb 0.01/h; Garret's "1/8 per shift" = 1/64/h.
#   - t_cap: trailwork cap, this year only (both proposals 0.5).
# These are only read when family == "boost".
TRAIL_HOURS_PER_POINT <- 8
apply_service_toggles <- function(volunteer, trailwork, toggles, family = "current",
                                   v_per_shift = 0.25, v_year_cap = 1, v_cap = 10,
                                   t_per_hour = 1/64, t_cap = 0.5, v_prior = 0) {
  if ("drop_trail" %in% toggles) trailwork <- 0
  if (identical(family, "boost")) {
    v_this <- pmin(volunteer * v_per_shift, v_year_cap)
    pmin(v_this + v_prior, v_cap) +
      pmin(trailwork * TRAIL_HOURS_PER_POINT * t_per_hour, t_cap)
  } else {
    volunteer + trailwork
  }
}

# build_app_formula(): wraps lottery_projection.R's build_ticket_formula()
# to also honour the "Drop log and +1 (use integer points)" checkbox, which
# only makes sense for the "current" family ("boost" doesn't use a log term
# at all, so the toggle is only offered while Original is selected -- see the
# formula_family observer in server()). Keeping this wrapper in app.R
# (rather than lottery_projection.R) keeps the canonical formulas in that
# file exactly matching the ones documented in ANALYSIS_LOG.md,
# uncomplicated by this app-only interactive toggle.
build_app_formula <- function(family, exp_val, mult_val, toggles) {
  if (identical(family, "current") && "no_log" %in% toggles) {
    function(n, k, s) exp_val ^ (n + k + 1) + mult_val * s
  } else {
    build_ticket_formula(family, exp_val, mult_val)
  }
}

# Volunteer history across the real data files, so "Boosted" can let
# volunteering accumulate year to year until a reset (Caleb's rule).
#
# Each yearly file's rows are linked to a runner_id by matching the
# ASCII-folded name to lottery_panel.csv's entry for the SAME year (97-100%
# match per year; 2026 carries runner_id itself). Linking by runner_id
# rather than by name across years also follows people whose name changed.
# Unmatched rows fall back to a name key, with no reset information.
#
# Resets applied (see prior_volunteer_boost()):
#   - starting the race: the panel's `ran` (2021-2025; 2020 was cancelled,
#     and 2026 results aren't in the panel, which doesn't matter for any
#     data year up to 2026);
#   - optionally, 3 straight years without applying (Caleb's dormancy
#     reset), from the panel's application years (2020 on). That rule is a
#     full reset: it also clears previous applications -- see
#     dormancy_prev_apps().
# Not modelled: the "missed trailwork deadline" reset (no data). Read once
# at startup.
name_key <- function(first, last) {
  tolower(trimws(gsub("\\s+", " ", iconv(paste(first, last), from = "", to = "ASCII", sub = ""))))
}
lottery_panel <- local({
  p <- tryCatch(read.csv("lottery_panel.csv", stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(p) || !all(c("year", "runner_id", "name", "ran") %in% names(p))) return(NULL)
  p$key <- name_key(p$name, "")
  p$ran <- as.logical(p$ran)
  p
})
# person_id(): "id:<runner_id>" when the runner can be identified (their own
# runner_id column, else a same-year name match in the panel), otherwise
# "nm:<name key>".
person_id <- function(year, key, runner_id = NULL) {
  rid <- if (!is.null(runner_id)) as.character(runner_id) else rep(NA_character_, length(key))
  if (!is.null(lottery_panel)) {
    m <- match(paste(year, key), paste(lottery_panel$year, lottery_panel$key))
    rid <- ifelse(is.na(rid) | rid == "", as.character(lottery_panel$runner_id[m]), rid)
  }
  ifelse(is.na(rid) | rid == "", paste0("nm:", key), paste0("id:", rid))
}
# reset_year(): for applicants in `data_year`, the latest year whose
# volunteering no longer counts (-Inf = none). Running the race in year r
# spends everything up to and including r's application; with
# `dormancy`, a gap of 3+ years without applying between applications a
# and b (b <= data_year) spends everything up to a.
reset_year <- function(data_year, dormancy = FALSE) {
  if (is.null(lottery_panel)) return(setNames(numeric(0), character(0)))
  p <- lottery_panel[lottery_panel$year < data_year, ]
  ran <- tapply(p$year[p$ran], paste0("id:", p$runner_id[p$ran]), max)
  out <- ran
  if (dormancy) {
    apps <- split(p$year, paste0("id:", p$runner_id))
    dorm <- vapply(apps, function(y) {
      y <- sort(unique(c(y, data_year)))
      gap <- which(diff(y) - 1 >= 3)
      if (length(gap)) y[max(gap)] else -Inf
    }, numeric(1))
    ids <- union(names(out), names(dorm))
    out <- pmax(ifelse(is.na(out[ids]), -Inf, out[ids]), ifelse(is.na(dorm[ids]), -Inf, dorm[ids]))
    names(out) <- ids
  }
  out
}
# dormancy_prev_apps(): Caleb's "3 straight years without applying" reset
# applied to n. For applicants in `data_year` whose panel application
# years (2020 on, plus this year) contain a gap of 3+ years, n counts only
# applications from the end of the latest such gap up to last year -- 0 if
# they're returning this year. Never raises n above the data's own
# Previous_Applications (which already reflects race-start resets).
# Applicants not found in the panel keep their n.
dormancy_prev_apps <- function(first, last, runner_id, data_year, prev_apps) {
  if (is.null(lottery_panel) || is.na(data_year) || is.null(first) || is.null(last)) return(prev_apps)
  pid <- person_id(data_year, name_key(first, last), runner_id)
  p <- lottery_panel[lottery_panel$year < data_year, ]
  apps <- split(p$year, paste0("id:", p$runner_id))
  since <- vapply(apps, function(y) {
    y <- sort(unique(c(y, data_year)))
    gap <- which(diff(y) - 1 >= 3)
    if (length(gap) == 0) return(NA_real_)
    b <- y[max(gap) + 1]
    sum(y >= b & y < data_year)
  }, numeric(1))
  n_reset <- unname(since[pid])
  ifelse(is.na(n_reset), prev_apps, pmin(prev_apps, n_reset))
}
volunteer_history <- local({
  specs <- list(
    "2022" = c("2022HLdata.csv", "Volunteer_Shifts", ""),
    "2023" = c("2023HLdata.csv", "Volunteer_Points", ""),
    "2024" = c("2024HLdata.csv", "Volunteer_Points", ""),
    "2025" = c("2025HLdata.csv", "Volunteer_Points", "latin1"),
    "2026" = c("2026HLdata.csv", "Volunteer_Points", "")
  )
  rows <- lapply(names(specs), function(yr) {
    s <- specs[[yr]]
    d <- tryCatch(read.csv(s[1], check.names = FALSE, fileEncoding = s[3], stringsAsFactors = FALSE),
                  error = function(e) NULL)
    if (is.null(d) || !all(c("First_Name", "Last_Name", s[2]) %in% names(d))) return(NULL)
    v <- suppressWarnings(as.numeric(d[[s[2]]]))
    v[is.na(v)] <- 0
    data.frame(year = as.integer(yr),
               person = person_id(as.integer(yr), name_key(d$First_Name, d$Last_Name), d$runner_id),
               v = v)
  })
  bind_rows(rows) %>% group_by(year, person) %>% summarise(v = sum(v), .groups = "drop")
})

# prior_volunteer_boost(): for applicants in `data_year`, the volunteer
# boost banked in EARLIER years since their last reset (each year capped
# at v_year_cap before summing). Returns 0 for anyone with no history, and
# for simulated years (no names), so those fall back to single-year
# volunteering.
prior_volunteer_boost <- function(first, last, data_year, v_per_shift, v_year_cap,
                                  runner_id = NULL, dormancy = FALSE) {
  if (is.null(first) || is.null(last) || is.na(data_year)) return(0)
  cut <- reset_year(data_year, dormancy)
  banked <- volunteer_history %>%
    filter(year < data_year) %>%
    mutate(cut = unname(cut[person]), cut = ifelse(is.na(cut), -Inf, cut)) %>%
    filter(year > cut) %>%
    group_by(person) %>%
    summarise(b = sum(pmin(v * v_per_shift, v_year_cap)), .groups = "drop")
  pid <- person_id(data_year, name_key(first, last), runner_id)
  out <- banked$b[match(pid, banked$person)]
  out[is.na(out)] <- 0
  out
}

# Presets for the "Boosted" family's sliders. Garret's = his email to
# Caleb (Nov 2026); Caleb's = his reply (ANALYSIS_LOG.md 2026-12-02).
boost_presets <- list(
  garret = list(exp = 2, f1 = 1, f2 = 0.5, f3 = 0.1,  v_per_shift = 0.25,  v_year_cap = 1,
                v_cap = 10, t_per_hour = 1/64, t_cap = 0.5),
  caleb  = list(exp = 3, f1 = 1, f2 = 0.5, f3 = 0.25, v_per_shift = 0.125, v_year_cap = 1,
                v_cap = 10, t_per_hour = 0.01, t_cap = 0.5)
)

# waitlist_priority_mc(): Caleb's "top of the waitlist" idea, by Monte
# Carlo on one pool's lottery-eligible applicants. Each rep draws `picks`
# winners (exponential race == weighted draw without replacement); the
# rest stay in that same draw order, which is how the waitlist is ordered
# and so also breaks ties. Then:
#   rule "topn": the `top_n` highest-ticket non-drawn applicants with at
#     least `min_apps` previous applications go to the front (ties at the
#     cutoff broken by draw order). min_apps = 0 is Caleb's option A as he
#     wrote it.
#   rule "years": Garret's 2026-12-02 wording -- up to `top_n` eligible
#     non-drawn applicants, ranked by previous applications first, then
#     tickets, ties by draw order.
#   rule "tier": everyone tied at the highest remaining previous-
#     applications value goes to the front, if that value >= min_apps
#     (Caleb's option B).
# Returns per-applicant P(drawn), P(front of waitlist), and the mean/10th/
# 90th percentile of how many people land at the front each year.
waitlist_priority_mc <- function(tickets, prev_apps, picks, rule, top_n = 15,
                                 min_apps = 2, reps = 1000, seed = 2027) {
  N <- length(tickets)
  drawn <- prio <- numeric(N)
  sizes <- integer(reps)
  if (N == 0 || picks <= 0) return(list(p_drawn = drawn, p_prio = prio, sizes = sizes))
  old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = globalenv()))
  set.seed(seed)
  picks <- min(picks, N)
  for (r in seq_len(reps)) {
    ord <- order(rexp(N) / tickets)
    won <- ord[seq_len(picks)]
    rest <- ord[-seq_len(picks)]
    drawn[won] <- drawn[won] + 1
    front <- integer(0)
    if (length(rest) > 0) {
      if (rule == "topn") {
        elig <- rest[prev_apps[rest] >= min_apps]
        front <- elig[order(-tickets[elig])][seq_len(min(top_n, length(elig)))]  # order() is stable: ties keep draw order
      } else if (rule == "years") {
        elig <- rest[prev_apps[rest] >= min_apps]
        front <- elig[order(-prev_apps[elig], -tickets[elig])][seq_len(min(top_n, length(elig)))]
      } else if (rule == "tier") {
        top <- max(prev_apps[rest])
        if (top >= min_apps) front <- rest[prev_apps[rest] == top]
      }
    }
    prio[front] <- prio[front] + 1
    sizes[r] <- length(front)
  }
  list(p_drawn = drawn / reps, p_prio = prio / reps, sizes = sizes)
}

# Nm/Nw are LOTTERY spots: drawn by the lottery, pre-selects excluded.
# Real years default to that year's actual lottery draws (lottery_panel.csv,
# status "drawn"); simulated years to Caleb's 2027 race cap of 300 (150 per
# pool) minus 2026-sized pre-selects (29 M / 11 F).
lottery_spots <- list(
  "2023" = c(M = 63, F = 68), "2024" = c(M = 77, F = 85),
  "2025" = c(M = 94, F = 103), "2026" = c(M = 96, F = 114),
  sim = c(M = 121, F = 139)
)
default_nm <- lottery_spots[["2026"]][["M"]]
default_nw <- lottery_spots[["2026"]][["F"]]

ui <- fluidPage(
  useShinyjs(),
  theme = bs_theme(bootswatch = "minty"),
  tags$head(
    tags$style(HTML("
      .intro-logo { display: flex; align-items: center; justify-content: flex-start; margin-bottom: 18px; }
      .intro-logo img { height: 80px; margin-right: 24px; border-radius: 10px; box-shadow: 0 2px 8px rgba(0,0,0,0.15); background: #222A2A; padding: 8px; }
      .intro-title { font-size: 2.1em; color: #B7822E; font-weight: bold; margin-bottom: 8px; }
      .odds-cols { display: flex; gap: 32px; }
      .odds-col { flex: 1 1 0; }
      .dt-compact-custom { font-size: 12px !important; }
      .dataTables_wrapper .dataTables_length,
      .dataTables_wrapper .dataTables_filter,
      .dataTables_wrapper .dataTables_info,
      .dataTables_wrapper .dataTables_paginate { font-size: 12px !important; }
      .collapsible-btn { margin-bottom: 10px; background: #e3e3e3; border: 1px solid #bbb; color: #333; font-weight: bold; }
      .collapsible-title { font-size: 1.15em; font-weight: bold; }
      .formula-box { background: #f4f4f4; padding: 10px 18px; border-radius: 8px; font-size: 1.05em; margin-bottom: 10px; }
      .formula-highlight { color: #A97B1C; font-weight: bold; }
      .odds-table-compact { font-size: 11px !important; }
      .dataTables_wrapper .odds-table-compact .dataTables_scrollHeadInner,
      .dataTables_wrapper .odds-table-compact .dataTables_scrollBody { max-width: 730px !important; }
    "))
  ),
  tags$div(
    class = "intro-logo",
    tags$img(src = "image1.png", alt = "Freestone Logo"),
    tags$div(class = "intro-title", "Lottery Design Choices")
  ),
  br(),
  actionButton("toggleIntro", "Show/Hide Introduction", icon = icon("info-circle")),
  hidden(
    div(id = "introPanel", wellPanel(includeMarkdown("intro.md")))
  ),
  br(),

  sidebarLayout(
    sidebarPanel(
      h4("Lottery Parameters"),
      selectInput(
        "formula_family", "Ticket formula:",
        choices = c(
          "Original (power + log service credit)" = "current",
          "Boosted: b^n x (1 + k + v + t)" = "boost"
        ),
        selected = "current"
      ),
      uiOutput("ticketFormula"),
      selectInput("year_select", "Data Year:",
                  choices = c("2026", "2025", "2024", "2023",
                              "2027 (simulated)" = "2027sim",
                              "2028 (simulated)" = "2028sim",
                              "2029 (simulated)" = "2029sim",
                              "2030 (simulated)" = "2030sim"),
                  selected = "2026"),
      conditionalPanel(
        condition = "input.year_select == '2027sim' || input.year_select == '2028sim' || input.year_select == '2029sim' || input.year_select == '2030sim'",
        actionLink("toggleSimInfo",
                   HTML("&#8505;&#65039; More info on the simulated data")),
        hidden(
          div(id = "simInfoPanel",
            helpText(
              "SIMULATED, not real: one seeded run of ",
              "generate_synthetic_years.R, advancing the real 2026 pool ",
              "forward under TODAY'S production formula (bootstrapped ",
              "rookies, panel-based retention/dormancy -- see that ",
              "script's header comment). Driven by whichever growth rate ",
              "the 'Applicant pool growth' dropdown further down is set ",
              "to (2026-11-02: used to be fixed at 25%/yr regardless of ",
              "that control; a separate file is pre-generated for each of ",
              "its three choices). Treat this as one plausible future ",
              "snapshot to explore hypothetical formulas against, not a ",
              "forecast."
            )
          )
        )
      ),
      sliderInput("exp", "Exponent / Base:", min = 2, max = 5, value = 2, step = 0.5),
      # The multiplier only applies to "Original"'s log(service+1) term --
      # "Boosted" doesn't have a separately-weighted service term (v and t
      # get their own scale/cap sliders below instead), so there's nothing
      # for this slider to do there.
      conditionalPanel(
        condition = "input.formula_family == 'current'",
        sliderInput("mult", "Service-Credit Multiplier:", min = 1, max = 10, value = 2)
      ),
      # "Boosted" (2026-11-02 "boosts" redesign, replacing the old
      # "garret_decoupled" proposal -- see lottery_projection.R's header
      # comment): Tickets = b^n * (1 + f + v + t), v and t in per-shift /
      # per-hour units (see apply_service_toggles()). `b` reuses the "Exponent / Base" slider above
      # (same control "Original" already uses for its base, default 2 for
      # both families per Garret's 2026-11-02 feedback), and stays a
      # normal adjustable slider. k, v, and t are now each a separate,
      # independently-capped LINEAR boost added to 1 -- not an exponent --
      # so e.g. k = 1.5 reads directly as "+150% tickets from finishes
      # alone." k now comes directly from the three "bonus for N finishes"
      # inputs in the Finish-Bonus Ramp section further down (2026-11-02:
      # replaced the old ramp/floor/cap mechanic for this family entirely
      # -- see derive_k_boosted()'s header comment); v and t get their own
      # scale/cap controls here, each designed to land in the same "0 to a
      # few" range as k.
      #
      # The explanatory helpText here is collapsible (2026-11-02, per
      # Garret's feedback), same show/hide idiom as every other collapsible
      # section in this file (toggleKRampInfo/kRampInfoPanel, etc.).
      conditionalPanel(
        condition = "input.formula_family == 'boost'",
        div(style = "margin-bottom: 8px;",
          tags$b("Load a proposal: "),
          actionButton("preset_garret", "Garret's (b=2)", class = "btn-sm"),
          actionButton("preset_caleb", "Caleb's (b=3)", class = "btn-sm")
        ),
        actionLink("toggleBoostInfo",
                   HTML("&#8505;&#65039; More info on the Boosted formula")),
        hidden(
          div(id = "boostInfoPanel",
            helpText(
              "b (the base above) controls only how steeply waiting (n) ",
              "matters. f (finishes), v (volunteering), and t (trailwork) ",
              "are each a separate boost added to 1 -- e.g. 1+f+v+t = 2.5 ",
              "means +150% tickets versus b^n alone. f comes from the ",
              "'bonus for N finishes' inputs further down.",
              br(), br(),
              "Caleb writes n as applications INCLUDING this year, so his ",
              "3^n is 3^(previous apps + 1) -- every ticket count times 3, ",
              "which changes no one's odds. The app shows previous apps.",
              br(), br(),
              "Volunteering accumulates across years (until a reset) when ",
              "the box below is ticked: each year's boost is capped at the ",
              "per-year maximum, then summed, then held to the lifetime ",
              "cap. Earlier years come from the 2022-2026 data files, ",
              "linked to each runner through the lottery site's records. ",
              "It resets when previous applications do: on starting the ",
              "race (results 2021-2025) and, if the 3-years-away reset is ",
              "ticked under Discrete Rules, after 3 straight years without ",
              "applying. The missed-trailwork-deadline reset isn't ",
              "modelled (no data). ",
              "Simulated years use this year's volunteering only. 1 ",
              "volunteer point = 1 shift. Caleb/David's per-category values ",
              "(0.10-0.15 base plus add-ons for long, overnight, or ",
              "critical shifts) aren't in our data, so one average value ",
              "per shift stands in for them (0.125, the table's median).",
              br(), br(),
              "Trailwork points in the data are 8-hour days, so the per-hour ",
              "value is applied to points x 8. Trailwork counts this year ",
              "only."
            )
          )
        ),
        sliderInput("v_per_shift", "Volunteer boost per shift:",
                    min = 0, max = 0.5, value = 0.125, step = 0.025),
        sliderInput("v_year_cap", "Volunteer max boost per year:",
                    min = 0, max = 2, value = 1, step = 0.25),
        checkboxInput("v_accumulate", "Volunteering accumulates across years (until reset)", TRUE),
        sliderInput("v_cap", "Volunteer lifetime cap (10 = no cap):",
                    min = 0, max = 10, value = 10, step = 0.25),
        sliderInput("t_per_hour", "Trailwork boost per hour:",
                    min = 0, max = 0.04, value = 0.01, step = 0.000125),
        sliderInput("t_cap", "Trailwork max boost (this year):",
                    min = 0, max = 2, value = 0.5, step = 0.25)
      ),
      numericInput("Nm", "Men's lottery spots (excl. pre-selects):", min = 0, max = 200, value = default_nm),
      numericInput("Nw", "Women's lottery spots (excl. pre-selects):", min = 0, max = 200, value = default_nw),
      helpText("Spots filled by the draw. Changing Data Year resets these to that year's actual ",
               "draws; simulated years use 121 M / 139 F (Caleb's 2027 cap of 300 = 150 per pool, ",
               "minus 2026-sized pre-selects). A guaranteed-entry rule, if active, uses some of them."),
      h4("Finish-Bonus Ramp (k)"),
      # Garret's UI feedback (2026-10-13, item 3): this explanatory helpText
      # used to always render inline, permanently eating sidebar space even
      # though most visits don't need it. Made collapsible, hidden by
      # default, using the EXACT same show/hide idiom this app already uses
      # everywhere else (introPanel/avgOddsPanel/oddsPanel/oddsDistPanel/
      # histAppsPanel/histFinPanel/projectionPanel, all a few lines above
      # and below this one): an actionLink/actionButton bound to a
      # server-side observeEvent() that calls shinyjs::toggle(id = ...) on a
      # div wrapped in hidden() so it starts closed. Reusing this pattern
      # (rather than introducing bslib::accordion or a <details> tag, which
      # nothing else in this file uses) keeps every collapsible section in
      # the app working the same way.
      actionLink("toggleKRampInfo",
                 HTML("&#8505;&#65039; More info on the finish bonus")),
      hidden(
        div(id = "kRampInfoPanel",
          helpText(
            "'Original' and 'Boosted' compute the finish bonus (k) ",
            "completely differently now. 'Original''s k ramps up with ",
            "each lifetime race finish, then deliberately DROPS BACK DOWN ",
            "to a floor -- so a mega-veteran (think Hardrock 100's ",
            "10+-time finishers, who get near-guaranteed entry) never ",
            "earns more benefit than someone who's finished exactly 'Ramp ",
            "length' times. Its 'Max finish-bonus boost (multiplier)' ",
            "slider sets how high that ramp is allowed to go, in the ",
            "intuitive 'Nx' unit: k is still an exponent there, so the cap ",
            "is k_cap = log_b(max_boost), where b is the 'Exponent / Base' ",
            "slider above. Defaults (ramp = 3, floor = 0.5, max boost = ",
            "2^1.5) exactly reproduce today's production rule.",
            br(), br(),
            "'Boosted' (2026-11-02: simplified away from a ramp entirely, ",
            "per Garret's request) just asks directly: how much boost for ",
            "exactly 1 finish, exactly 2 finishes, or 3-or-more finishes? ",
            "No ramp, no floor, no cap to convert -- three plain numbers, ",
            "each read straight into k. Defaults (1 / 0.5 / 0.1) mean a ",
            "single finish doubles your tickets from k alone (1+1=2), a ",
            "2nd finish is worth less (+50%), and 3+ finishes less still ",
            "(+10%) -- deliberately NOT a ramp-up shape."
          )
        )
      ),
      # "Original": completely unchanged. Default max_boost value is
      # 2^1.5 (~2.83x), chosen so that, at "Original"'s production
      # defaults (Exponent/Base = 2, Ramp length = 3), log_2(2^1.5) = 1.5
      # = 0.5*3 EXACTLY -- i.e. this default reproduces the old hardcoded
      # cap bit-for-bit, which is why "Original" at its default slider
      # state still reproduces 2026's Weighted_Finishes exactly (see
      # ANALYSIS_LOG.md's 2026-10-13 regression-test entry).
      conditionalPanel(
        condition = "input.formula_family == 'current'",
        sliderInput("k_ramp", "Ramp length (finishes until the bonus maxes out):",
                    min = 1, max = 6, value = 3, step = 1),
        sliderInput("k_floor", "Floor (k value once past the ramp):",
                    min = 0, max = 1.5, value = 0.5, step = 0.25),
        sliderInput("max_boost", "Max finish-bonus boost (multiplier):",
                    min = 1.01, max = 20, value = 2^1.5, step = 0.1)
        # Caption folded into the collapsible "More info on the finish
        # bonus" panel above (2026-11-02) -- it already explains k_cap =
        # log_b(max_boost) and the default's rationale; no need to repeat
        # it inline every time this slider shows.
      ),
      # "Boosted": no ramp at all (2026-11-02, per Garret's "simplify the
      # finish-bonus ramp" feedback) -- just ask for the bonus at each
      # finish count directly, in k's own native units (see
      # derive_k_boosted()'s header comment, top of file). Deliberately
      # NOT monotonic by default: 1 finish is worth MORE than 2 or 3+,
      # unlike "Original"'s ramp-up shape.
      conditionalPanel(
        condition = "input.formula_family == 'boost'",
        sliderInput("boost_finish_1", "Finish bonus (f) for 1 finish:",
                    min = 0, max = 2, value = 1, step = 0.05),
        sliderInput("boost_finish_2", "Finish bonus (f) for 2 finishes:",
                    min = 0, max = 2, value = 0.5, step = 0.05),
        sliderInput("boost_finish_3plus", "Finish bonus (f) for 3 or more finishes:",
                    min = 0, max = 2, value = 0.25, step = 0.05)
      ),
      plotOutput("kRampPlot", height = "220px"),
      hr(),
      h4("Discrete Rules"),
      # Generalizes what used to be a hardcoded "3+ year applicant" rule
      # into a pickable threshold, so Caleb can compare guaranteeing entry
      # on the 3rd, 4th, or 5th try instead of only ever seeing the 4th-try
      # version. "Guaranteed by your 4th try" (threshold = 3 prior losses)
      # reproduces the app's previous behavior exactly.
      selectInput(
        "auto_at", "Guaranteed-entry rule:",
        choices = c(
          "None (no automatic guarantee)" = "none",
          "Guaranteed by your 3rd try (2 prior losses)" = "2",
          "Guaranteed by your 4th try (3 prior losses)" = "3",
          "Guaranteed by your 5th try (4 prior losses)" = "4"
        ),
        selected = "none"
      ),
      checkboxInput("auto_zero_finishes_only",
                    "...but only guarantee applicants with zero previous finishes",
                    FALSE),
      br(),
      checkboxInput("no_firsttime_zero", "Disallow first-time applicants with no finishes", FALSE),
      # Caleb's proposal (ANALYSIS_LOG.md 2026-12-02): a full reset --
      # previous applications AND banked volunteering -- after 3 straight
      # years without applying. Production already applies it to n
      # (ANALYSIS_LOG.md 2026-12-03 (4)), so on real data this mostly
      # affects volunteering plus a few applicants the system missed. An
      # undecided OPTION (Garret, 2026-12-03): off by default under every
      # formula and preset, so nothing turns it on but the user.
      checkboxInput("dormancy_reset",
                    "Option (undecided): reset previous applications and banked volunteering after 3 straight years without applying",
                    FALSE),
      helpText("The real lottery already does this to previous applications: in the 2023-2026 ",
               "data, nearly everyone away 3+ years came back at 0. Ticking it applies the same ",
               "reset to banked volunteering, and to the few applicants the system missed (4 in ",
               "2026). Real data years only; uses each runner's application history since 2020."),
      br(),
      # Caleb's "top of the waitlist" idea (ANALYSIS_LOG.md 2026-12-02).
      # Works with either formula; see waitlist_priority_mc().
      selectInput(
        "wl_rule", "Waitlist priority rule:",
        choices = c(
          "None (waitlist is purely random draw order)" = "none",
          "Top N ticket holders go to the front (Caleb's option A)" = "topn",
          "Up to N, most previous applications first, then tickets (agreed wording)" = "years",
          "Highest remaining application count goes to the front (Caleb's option B)" = "tier"
        ),
        selected = "years"
      ),
      conditionalPanel(
        condition = "input.wl_rule != 'none'",
        conditionalPanel(
          condition = "input.wl_rule == 'topn' || input.wl_rule == 'years'",
          numericInput("wl_n", "N (front-of-waitlist spots per pool):", min = 1, max = 60, value = 15)
        ),
        numericInput("wl_min_apps", "Only applicants with at least this many PREVIOUS applications:",
                     min = 0, max = 6, value = 4),
        helpText("Default 4 = the agreed wording, 'at least 5 applications as counted in the ",
                 "ticket formula' (which counts this year). Set 0 to apply option A with no ",
                 "minimum, as Caleb first wrote it. Ties at the cutoff are broken by draw ",
                 "order, the same random order the rest of the waitlist uses.")
      ),
      br(),
      checkboxGroupInput(
        inputId = "odds_toggles",
        label   = "Odds adjustments (select any):",
        choices = c(
          "Drop trailwork (keep volunteering)"     = "drop_trail",
          "Drop log and +1 (use integer points)"   = "no_log"
        ),
        selected = character(0)
      ),
      hr(),
      radioButtons("odds_method", "Odds Calculation Method:",
                   choices = c("Deterministic (Fast)" = "deterministic",
                               "Monte Carlo (N = 1,000, Slow)" = "mc1000",
                               "Monte Carlo (N = 10,000, Slower)" = "mc10000"),
                   selected = "deterministic"),
      hr(),
      h4("Example Applicant Profile"),
      sliderInput("apps", label = "Previous Applications", min = 0, max = 6, value = 0),
      sliderInput("finishes", label = "Previous Finishes", min = 0, max = 5, value = 0),
      sliderInput("volunteer", label = "Volunteer Points (shifts this year)", min = 0, max = 30, value = 0),
      conditionalPanel(
        condition = "input.formula_family == 'boost' && input.v_accumulate",
        sliderInput("volunteer_years", label = "Earlier years volunteering this much (since last reset)",
                    min = 0, max = 8, value = 0)
      ),
      sliderInput("trailwork", label = "Extra Trailwork Points (1 point = 8 hours)", min = 0, max = 10, value = 0),
      h5("Your tickets in the lottery:"),
      verbatimTextOutput("userTickets"),
      hr(),
      h5(textOutput("statsTitle", inline = TRUE)),
      textOutput("avgAppsStats"),
      textOutput("avgFinishesStats"),
      textOutput("trailworkStats"),
      textOutput("volunteerStats"),
      hr(),
      h4("Multi-Year Projection (Men)"),
      helpText("A fast, simplified ('lite') multi-year projection -- good for exploring tradeoffs ",
               "quickly, but it does not model the dormant-applicant reservoir that ",
               "ANALYSIS_LOG.md's full cohort_sim.R simulation does, so it will look ",
               "somewhat more optimistic than that write-up. Men's pool only (the ",
               "analysis found formula choice barely matters for the women's pool)."),
      selectInput("growth_rate", "Applicant pool growth:",
                  choices = c("10% / yr (conservative)" = "10",
                              "25% / yr (recent actual trend)" = "25",
                              "30% / yr (aggressive)" = "30"),
                  selected = "25"),
      numericInput("years_to_project", "Years to project:", min = 3, max = 10, value = 8),
      actionButton("runProjection", "Run multi-year projection", class = "collapsible-btn")
    ),
    mainPanel(
      h3("Lottery Odds Summary"),
      actionButton("toggleAvgOdds", "Show/Hide Average Odds by Previous Applications", class = "collapsible-btn"),
      tags$div(
        id = "avgOddsPanel",
        fluidRow(
          column(6, h5("Women (F)"), DTOutput("avgOddsW")),
          column(6, h5("Men (M)"), DTOutput("avgOddsM"))
        )
      ),
      br(),
      h3("Detailed Odds"),
      actionButton("toggleOdds", "Show/Hide Full Detail Lottery Odds", class = "collapsible-btn"),
      tags$div(
        id = "oddsPanel",
        fluidRow(
          column(6, h5("Women (F)"), DTOutput("oddsW")),
          column(6, h5("Men (M)"), DTOutput("oddsM"))
        )
      ),
      br(),
      h3("Distribution of Odds (Tickets vs Odds)"),
      actionButton("toggleOddsDist", "Show/Hide Distribution of Odds", class = "collapsible-btn"),
      tags$div(
        id = "oddsDistPanel",
        fluidRow(
          column(6, plotOutput("oddsDistW")),
          column(6, plotOutput("oddsDistM"))
        )
      ),


      br(),
      actionButton("toggleHistApps", "Show/Hide Picks by Previous Applications", class="collapsible-btn"),
      tags$div(
        id = "histAppsPanel",
        tags$div(class = "collapsible-title", "Expected Distribution of Picks by Previous Applications"),
        fluidRow(
          column(6, plotOutput("histW")),
          column(6, plotOutput("histM"))
        )
      ),
      br(),
      actionButton("toggleHistFin", "Show/Hide Picks by Weighted Finishes", class="collapsible-btn"),
      tags$div(
        id = "histFinPanel",
        tags$div(class = "collapsible-title", "Expected Distribution of Picks by Weighted Finishes (k)"),
        fluidRow(
          column(6, plotOutput("finHistW")),
          column(6, plotOutput("finHistM"))
        )
      ),
      br(),
      conditionalPanel(
        condition = "input.wl_rule != 'none'",
        h3("Waitlist Priority (Caleb's top-of-waitlist rule)"),
        helpText("1,000 simulated draws on the pool shown above. 'Front of waitlist' is the chance ",
                 "you're not drawn but land in the priority group. Caleb's numbers: about 75% of ",
                 "the top waitlist spots end up starting, and about 21% of the race cap runs off the ",
                 "waitlist (roughly 32 per pool at a 300-runner cap)."),
        verbatimTextOutput("wlSummary"),
        fluidRow(
          column(6, h5("Women (F)"), tableOutput("wlTableW")),
          column(6, h5("Men (M)"), tableOutput("wlTableM"))
        )
      ),
      br(),
      # Guaranteed-Entry Snapshot (corrected 2026-10-13 -- the prior round put
      # this wellPanel() INSIDE the collapsible "Multi-Year Projection"
      # projectionPanel div, which was self-contradictory: the box's own
      # label says "(this year's data, no projection needed)," so nesting it
      # inside the projection section's collapsible panel made no sense.
      # Placed here instead as its own standalone sibling element in the
      # mainPanel flow: after all of the odds-results content above (Lottery
      # Odds Summary / Detailed Odds / Distribution of Odds / the two
      # picks-by histograms) and before the Multi-Year Projection section
      # begins below -- NOT a descendant of projectionPanel or any
      # projection-specific wrapper. Still wrapped in conditionalPanel so it
      # only takes up space once a guaranteed-entry rule is actually
      # selected -- see ANALYSIS_LOG.md for the full reasoning.
      conditionalPanel(
        condition = "input.auto_at != 'none'",
        wellPanel(
          h4("Guaranteed-Entry Snapshot (this year's data, no projection needed)"),
          textOutput("autoSnapshot")
        )
      ),
      br(),
      actionButton("toggleProjection", "Show/Hide Multi-Year Projection", class = "collapsible-btn"),
      tags$div(
        id = "projectionPanel",
        tags$div(class = "collapsible-title", "Multi-Year Projection (Men's pool)"),
        h5("Does the current guaranteed-entry rule become oversubscribed?"),
        tableOutput("autoTierTable"),
        plotOutput("autoTierPlot"),
        br(),
        h5("How fast does a persistent first-timer get in? (Original vs Boosted b=2 vs Boosted b=3)"),
        helpText("A man who first applies next year, has no finishes, volunteering or trailwork, ",
                 "and applies every year until drawn. Each formula uses its own settings (2026 ",
                 "rules; Garret's and Caleb's presets), whatever the sidebar shows. Lottery ",
                 "spots and growth come from the sidebar. The projection is simplified: ",
                 "no waitlist call-ups and no dormant applicants returning."),
        plotOutput("convergencePlot")
      )
    )
  )
)

# Wrap simulate_odds call with progress bar
withProgressSimulate <- function(tix, picks, n_sim, label = "Running Monte Carlo...") {
  withProgress(message = label, value = 0.3, {
    Sys.sleep(0.1)  # Allow UI to update
    simulate_odds(tix, picks, n_sim)
  })
}


server <- function(input, output, session) {

  # 2026-11-02: "k_ramp"/"k_floor"/"max_boost" moved into "current"'s own
  # conditionalPanel and "Boosted" got its own dedicated, fixed-default
  # finish-bonus sliders (boost_finish_1/2/3plus) -- so there is no longer
  # any slider SHARED between the two formula families whose default needs
  # nudging on switch (every one of them now belongs to exactly one
  # family). The observeEvent that used to live here (nudging k_ramp/
  # max_boost on entering "Boosted") is gone; nothing replaced it.

  # "Load a proposal" buttons: set every Boosted slider to Garret's or
  # Caleb's rules (boost_presets, top of file).
  apply_preset <- function(p) {
    updateSliderInput(session, "exp", value = p$exp)
    updateSliderInput(session, "boost_finish_1", value = p$f1)
    updateSliderInput(session, "boost_finish_2", value = p$f2)
    updateSliderInput(session, "boost_finish_3plus", value = p$f3)
    updateSliderInput(session, "v_per_shift", value = p$v_per_shift)
    updateSliderInput(session, "v_year_cap", value = p$v_year_cap)
    updateSliderInput(session, "v_cap", value = p$v_cap)
    updateSliderInput(session, "t_per_hour", value = p$t_per_hour)
    updateSliderInput(session, "t_cap", value = p$t_cap)
    updateCheckboxInput(session, "v_accumulate", value = TRUE)
  }
  observeEvent(input$year_select, {
    sp <- lottery_spots[[if (grepl("sim$", input$year_select)) "sim" else input$year_select]]
    if (!is.null(sp)) {
      updateNumericInput(session, "Nm", value = sp[["M"]])
      updateNumericInput(session, "Nw", value = sp[["F"]])
    }
  }, ignoreInit = TRUE)
  observeEvent(input$preset_garret, apply_preset(boost_presets$garret))
  observeEvent(input$preset_caleb, apply_preset(boost_presets$caleb))
  # The base slider is shared: Original's production value is 2, and
  # Boosted opens on Caleb's b = 3 (the working design since 2026-12-02;
  # its other sliders already start at his values). The 3-years-away
  # reset is deliberately NOT tied to either formula or preset: it's an
  # undecided option (Garret, 2026-12-03), off unless ticked.
  #
  # "Drop log and +1" only means something for Original (Boosted has no
  # log term), so it's offered only there.
  observeEvent(input$formula_family, {
    updateSliderInput(session, "exp", value = if (input$formula_family == "boost") 3 else 2)
    ch <- c("Drop trailwork (keep volunteering)" = "drop_trail")
    if (input$formula_family == "current") ch <- c(ch, "Drop log and +1 (use integer points)" = "no_log")
    updateCheckboxGroupInput(session, "odds_toggles", choices = ch,
                             selected = intersect(input$odds_toggles, ch))
  }, ignoreInit = TRUE)

  # Shared by base_data() and the example applicant: the Boosted service
  # boost for given volunteer/trailwork points and banked prior-year boost.
  boost_service <- function(volunteer, trailwork, v_prior = 0) {
    apply_service_toggles(volunteer, trailwork, input$odds_toggles, input$formula_family,
                          v_per_shift = input$v_per_shift, v_year_cap = input$v_year_cap,
                          v_cap = input$v_cap, t_per_hour = input$t_per_hour,
                          t_cap = input$t_cap, v_prior = v_prior)
  }

  observeEvent(input$toggleIntro, { shinyjs::toggle(id = "introPanel") })
  # Garret's UI feedback item 3 (2026-10-13): collapsible finish-bonus-ramp
  # explanation, same toggle idiom as every other collapsible section here.
  observeEvent(input$toggleKRampInfo, { shinyjs::toggle(id = "kRampInfoPanel") })
  # 2026-11-02: collapsible "More info on the Boosted formula" explanation,
  # same idiom.
  observeEvent(input$toggleBoostInfo, { shinyjs::toggle(id = "boostInfoPanel") })
  # 2026-11-02: collapsible "More info on the simulated data" explainer,
  # same idiom.
  observeEvent(input$toggleSimInfo, { shinyjs::toggle(id = "simInfoPanel") })
  observeEvent(input$toggleAvgOdds, { shinyjs::toggle(id = "avgOddsPanel") })
  observeEvent(input$toggleOdds, { shinyjs::toggle(id = "oddsPanel") })
  observeEvent(input$toggleOddsDist, { shinyjs::toggle(id = "oddsDistPanel") })
  observeEvent(input$toggleHistApps, { toggle("histAppsPanel") })
  observeEvent(input$toggleHistFin, { toggle("histFinPanel") })
  observeEvent(input$toggleProjection, { toggle("projectionPanel") })

  # Memoized simulate_odds including every input that can change which
  # people are even eligible to be drawn (tix and picks already reflect
  # the formula/year/rule choices by the time they get here, since they're
  # computed from them -- year/rule/no_firsttime_zero are included too only
  # as an extra safety net against cache collisions, not because tix/picks
  # alone could ever be ambiguous in practice).
  memo_simulate_odds <- memoise::memoise(function(tix, picks, n_sim, exp_val, mult_val, year, rule, zero_finishes_only, no_firsttime_zero) {
    withProgressSimulate(tix, picks, n_sim)
  })


  # Reactive selector for display odds column
  display_odds_col <- reactive({
    if (input$odds_method %in% c("mc1000", "mc10000")) "Odds_MC" else "Odds_Exact"
  })

  # Show dynamic ticket formula, reflecting the chosen formula family and
  # both optional odds-adjustment toggles, using an example applicant built
  # from the "Example Applicant Profile" sliders below.
  output$ticketFormula <- renderUI({
    exp_val <- input$exp
    mult_val <- input$mult
    family <- input$formula_family
    toggles <- input$odds_toggles
    apps <- input$apps
    # "current" ramps k from a raw finish count via the ramp/floor/cap
    # mechanic; "boost" reads k directly off the three "bonus for N
    # finishes" sliders (derive_k_boosted() -- no ramp to compute).
    k_val <- if (identical(family, "boost")) {
      derive_k_boosted(input$finishes, input$boost_finish_1, input$boost_finish_2, input$boost_finish_3plus)
    } else {
      derive_k_from_finishes(input$finishes, input$k_ramp, input$k_floor,
                              k_cap = garret_k_cap(input$max_boost, exp_val))
    }
    v_sim <- input$volunteer
    t_sim <- if ("drop_trail" %in% toggles) 0 else input$trailwork

    formula_text <- switch(
      family,
      "current" = if ("no_log" %in% toggles) {
        paste0(exp_val, "^(", k_val, " + ", apps, " + 1) + ", mult_val, " * (", v_sim, " + ", t_sim, ")")
      } else {
        paste0(exp_val, "^(", k_val, " + ", apps, " + 1) + ", mult_val, " * log(", v_sim, " + ", t_sim, " + 1)")
      },
      "boost" = {
        # Same rescale apply_service_toggles() applies for this family in
        # base_data()/userTickets -- v and t each capped -- shown here so
        # the live display always matches what the actual draw uses.
        v_year <- pmin(v_sim * input$v_per_shift, input$v_year_cap)
        v_prior <- if (isTRUE(input$v_accumulate)) v_year * input$volunteer_years else 0
        v_contrib <- round(pmin(v_year + v_prior, input$v_cap), 2)
        t_contrib <- round(pmin(t_sim * TRAIL_HOURS_PER_POINT * input$t_per_hour, input$t_cap), 2)
        paste0(exp_val, "^", apps, " * (1 + ", k_val, " + ", v_contrib, " + ", t_contrib, ")")
      }
    )
    HTML(paste0("<div class='formula-box'><span class='formula-highlight'>Tickets = ", formula_text, "</span></div>"))
  })

  # kRampPlot: small, always-visible visualization of the k(finishes)
  # ramp-then-floor shape, so moving the k_ramp/k_floor sliders is visually
  # obvious without having to dig through the odds tables below. Plots
  # finishes 0-10 (per task spec) against k under the CURRENT slider
  # settings, alongside today's fixed production rule (ramp=3, floor=0.5)
  # as a reference, so it's immediately clear whether/how the shape has
  # changed -- directly illustrating "no one becomes a Hardrock-style lock"
  # regardless of where the sliders are set (the line always flattens, it
  # just flattens to a different floor and after a different ramp).
  output$kRampPlot <- renderPlot({
    finishes <- 0:10
    # "Your settings" means something different per family now: "current"
    # still ramps via k_ramp/k_floor/max_boost; "boost" reads k straight
    # off the three "bonus for N finishes" sliders (no ramp to compute).
    your_k <- if (identical(input$formula_family, "boost")) {
      derive_k_boosted(finishes, input$boost_finish_1, input$boost_finish_2, input$boost_finish_3plus)
    } else {
      derive_k_from_finishes(finishes, input$k_ramp, input$k_floor,
                              k_cap = garret_k_cap(input$max_boost, input$exp))
    }
    dd <- data.frame(
      finishes = rep(finishes, 2),
      k = c(derive_k_from_finishes(finishes, 3, 0.5), your_k),
      which = rep(c("Current production rule (ramp 3, floor 0.5)", "Your settings"),
                  each = length(finishes))
    )
    ggplot(dd, aes(x = finishes, y = k, color = which)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      scale_color_manual(values = c(
        "Current production rule (ramp 3, floor 0.5)" = "grey60",
        "Your settings" = "#B7822E"
      )) +
      scale_x_continuous(breaks = finishes) +
      labs(x = "Lifetime race finishes", y = "k (finish bonus)",
           title = "No one becomes a Hardrock-style lock", color = NULL) +
      theme_minimal() +
      theme(legend.position = "bottom", legend.text = element_text(size = 8),
            plot.title = element_text(size = 11))
  })

  # base_data(): loads the selected year's applicant pool and computes each
  # applicant's k (weighted finishes) and tickets.
  #
  # IMPORTANT FIX: the 2026 export (2026HLdata.csv) does not carry a raw
  # Previous_Finishes count at all -- it supplies the already-weighted k
  # value directly, under a column named Weighted_Finishes (see
  # ANALYSIS_LOG.md). The older files (2023-2025) carry a raw finish COUNT
  # instead, under Previous_Finishes, which has to be translated onto the
  # 0/.5/1/1.5(/.5) scale via derive_k_from_finishes(). Branching on which
  # column is actually present is the fix for a real bug: previously, this
  # function unconditionally looked for Previous_Finishes, so selecting
  # "2026" in the Data Year dropdown crashed the whole app.
  base_data <- reactive({
    # Simulated years depend on the "Applicant pool growth" dropdown (down
    # in the Multi-Year Projection section -- same input$growth_rate it
    # already drives there, values "10"/"25"/"30") per Garret's 2026-11-02
    # feedback: generate_synthetic_years.R pre-generates one file PER
    # (year, growth rate) combination, so picking a different growth rate
    # here switches which pre-generated pool loads, instead of always
    # showing the one baked in at 25%/yr.
    sim_year <- sub("sim$", "", input$year_select)
    fname <- switch(input$year_select,
                    "2026" = "2026HLdata.csv",
                    "2025" = "2025HLdata.csv",
                    "2024" = "2024HLdata.csv",
                    "2023" = "2023HLdata.csv",
                    sprintf("synthetic_%s_g%02dHLdata.csv", sim_year, as.numeric(input$growth_rate)))
    df <- read.csv(fname, stringsAsFactors = FALSE)

    # 2026 is the only file with a Status column, and it includes 40
    # "denied" applicants who were rejected before ever being assigned a
    # Lottery Pool -- their Lottery.Pool is NA, not "M"/"F". Left in, they
    # turn Gender NA, which then poisons sum(Gender == ... & ...) with NA
    # as soon as anything (like the automatic-entry rule) tries to count
    # them. cohort_sim.R's load_pool_2026() already excludes them for the
    # same reason -- they were never real lottery participants.
    if ("Status" %in% names(df)) {
      df <- df %>% filter(Status != "denied")
    }

    if ("Weighted_Finishes" %in% names(df)) {
      # 2026: no raw finish count in the export, only the already-k-mapped
      # Weighted_Finishes. Reconstruct an approximate raw count (see
      # reconstruct_2026_raw_finishes()'s header comment for the full
      # investigation/rationale -- short version: use the panel's own
      # observed race finishes, NOT panel_prior_wins, to unmask 4+-time
      # veterans hiding in the 0.5 floor bucket) so "Original"'s
      # k_ramp/k_floor sliders and "Boosted"'s bonus-per-finish sliders
      # both have real raw material to work with on this year's data too,
      # not just on 2023-2025's native Previous_Finishes column.
      df$Weighted_Finishes <- as.numeric(df$Weighted_Finishes)
      df$Previous_Finishes <- reconstruct_2026_raw_finishes(df$Weighted_Finishes, df$runner_id)
    } else {
      df$Previous_Finishes <- as.numeric(df$Previous_Finishes)
    }
    # "current" ramps k from the raw finish count; "boost" reads k
    # directly off the three "bonus for N finishes" sliders -- see
    # derive_k_boosted()'s header comment, top of file.
    df$k <- if (identical(input$formula_family, "boost")) {
      derive_k_boosted(df$Previous_Finishes, input$boost_finish_1, input$boost_finish_2, input$boost_finish_3plus)
    } else {
      derive_k_from_finishes(df$Previous_Finishes, input$k_ramp, input$k_floor,
                              k_cap = garret_k_cap(input$max_boost, input$exp))
    }

    df <- df %>% mutate(
      Gender = ifelse(Lottery.Pool == "F", "Female", "Male"),
      Previous_Applications = as.numeric(Previous_Applications),
      Volunteer_Points = pmin(as.numeric(Volunteer_Points), 30),
      Extra_Trailwork_Points = pmin(as.numeric(Extra_Trailwork_Points), 10)
    )

    # Caleb's dormancy reset (real years only: simulated pools have no
    # application history). Applies under either formula.
    if (isTRUE(input$dormancy_reset) && all(c("First_Name", "Last_Name") %in% names(df))) {
      df$Previous_Applications <- dormancy_prev_apps(
        df$First_Name, df$Last_Name, df$runner_id,
        suppressWarnings(as.integer(input$year_select)), df$Previous_Applications)
    }

    v_prior <- 0
    if (identical(input$formula_family, "boost") && isTRUE(input$v_accumulate) &&
        all(c("First_Name", "Last_Name") %in% names(df))) {
      v_prior <- prior_volunteer_boost(df$First_Name, df$Last_Name,
                                       suppressWarnings(as.integer(input$year_select)),
                                       input$v_per_shift, input$v_year_cap,
                                       runner_id = df$runner_id,
                                       dormancy = isTRUE(input$dormancy_reset))
    }
    df$service <- boost_service(df$Volunteer_Points, df$Extra_Trailwork_Points, v_prior)
    formula_fn <- build_app_formula(input$formula_family, input$exp, input$mult, input$odds_toggles)
    df$tickets <- formula_fn(df$Previous_Applications, df$k, df$service)
    df
  })

  # Show user's ticket count for chosen slider profile (same formula logic
  # as base_data(), applied to the hypothetical example applicant instead
  # of the real data).
  output$userTickets <- renderText({
    k_sim <- if (identical(input$formula_family, "boost")) {
      derive_k_boosted(input$finishes, input$boost_finish_1, input$boost_finish_2, input$boost_finish_3plus)
    } else {
      derive_k_from_finishes(input$finishes, input$k_ramp, input$k_floor,
                              k_cap = garret_k_cap(input$max_boost, input$exp))
    }
    v_sim <- pmin(input$volunteer, 30)
    t_sim <- pmin(input$trailwork, 10)
    v_prior <- if (isTRUE(input$v_accumulate)) {
      pmin(v_sim * input$v_per_shift, input$v_year_cap) * input$volunteer_years
    } else 0
    s_sim <- boost_service(v_sim, t_sim, v_prior)
    formula_fn <- build_app_formula(input$formula_family, input$exp, input$mult, input$odds_toggles)
    round(formula_fn(input$apps, k_sim, s_sim), 2)
  })

  # Marks applicants Auto-Selected (per the guaranteed-entry rule),
  # Removed (per the "disallow first-time zero-finish applicants" rule),
  # or left as ordinary Lottery entrants.
  processed_data <- reactive({
    df <- base_data()
    df$SelectionStatus <- "Lottery"

    # Pre-selects (2026 only) already have a guaranteed spot through a
    # channel unrelated to the ticket formula -- volunteer lottery, sponsor
    # spot, previous-year podium, etc. (see Pre_Selection_Reason) -- and
    # don't compete for the Nm/Nw lottery slots, exactly as
    # ANALYSIS_LOG.md's "125 per pool (incl. pre-selects) -> 96/114 lottery
    # picks" describes. Marking them here, before the discretionary
    # auto_at rule below, means Nm/Nw correctly represent lottery-only
    # slots whenever 2026 data (the only year with this column) is loaded.
    # Their own status ("Pre-selected", not "Auto-Selected"), because only
    # guaranteed-entry ("Auto-Selected") people use up Nm/Nw lottery spots
    # in assigned_data(). Until 2026-12-03 pre-selects shared the
    # Auto-Selected label and were subtracted too, silently turning Nm/Nw
    # into total race spots (ANALYSIS_LOG.md 2026-12-03 (2)).
    if ("Status" %in% names(df)) {
      df$SelectionStatus[df$Status == "preselect"] <- "Pre-selected"
    }

    if (input$auto_at != "none") {
      threshold <- as.numeric(input$auto_at)
      eligible <- df$Previous_Applications >= threshold
      if (input$auto_zero_finishes_only) eligible <- eligible & (df$k == 0)
      df$SelectionStatus[eligible & df$SelectionStatus == "Lottery"] <- "Auto-Selected"
    }

    if (input$no_firsttime_zero) {
      # Uses k == 0 rather than the raw Previous_Finishes count. For 2026,
      # Previous_Finishes is now populated too (see base_data()'s
      # reconstruct_2026_raw_finishes() call), but it's only an
      # approximation reconstructed from the panel, whereas k == 0 means
      # exactly the same thing (zero weighted finishes) either way and is
      # always exact regardless of which year is loaded. Guarded to only
      # ever downgrade an ordinary "Lottery" row, so it can never
      # clobber a pre-select's or auto_at's guaranteed status.
      df$SelectionStatus[df$SelectionStatus == "Lottery" &
                            df$Previous_Applications == 0 & df$k == 0] <- "Removed"
    }

    df
  })

  # Simplified assigned_data() reactive function
  assigned_data <- reactive({
    df <- processed_data()
    n_picks_w <- max(0, input$Nw - sum(df$Gender == "Female" & df$SelectionStatus == "Auto-Selected"))
    n_picks_m <- max(0, input$Nm - sum(df$Gender == "Male" & df$SelectionStatus == "Auto-Selected"))

    df$Odds_Exact <- NA_real_
    df$Odds_MC <- NA_real_

    run_mc <- input$odds_method %in% c("mc1000", "mc10000")
    n_sim <- switch(input$odds_method,
                    "mc1000" = 1000,
                    "mc10000" = 100000,
                    0)

    for (gender in c("Female", "Male")) {
      idx <- which(df$Gender == gender & df$SelectionStatus == "Lottery")
      picks <- ifelse(gender == "Female", n_picks_w, n_picks_m)

      if (length(idx) > 0 && picks > 0) {
        tix <- df$tickets[idx]

        # Direct calculation - no memoization needed, super fast
        df$Odds_Exact[idx] <- calc_lottery_odds(tix, picks)

        # Only memoize the slow Monte Carlo simulations
        if (run_mc) {
          df$Odds_MC[idx] <- memo_simulate_odds(
            tix = tix,
            picks = picks,
            n_sim = n_sim,
            exp_val = input$exp,
            mult_val = input$mult,
            year = input$year_select,
            rule = input$auto_at,
            zero_finishes_only = input$auto_zero_finishes_only,
            no_firsttime_zero = input$no_firsttime_zero
          )
        }
      } else if (length(idx) > 0) {
        # picks <= 0: the guaranteed-entry tier (Auto-Selected) already
        # equals or exceeds this year's Nm/Nw slots on its own, so nobody
        # left in "Lottery" status has ANY chance of being drawn -- their
        # true odds are exactly 0, not unknown. Found while chasing the
        # 2026-10-13 "points piling up at 100%" bug report: with this
        # branch missing, these rows were left at the NA_real_ default
        # instead, which ggplot silently drops from oddsDistW/M (not the
        # reported symptom, but discovered via regression testing while
        # fixing it) and which would also silently distort any mean()
        # computed over Display_Odds elsewhere (avgOddsW/M already pass
        # na.rm = TRUE, so those just under-count rather than crash).
        df$Odds_Exact[idx] <- 0
        df$Odds_MC[idx] <- 0
      }

      # Handle auto-selected and removed cases
      df$Odds_Exact[df$Gender == gender & df$SelectionStatus %in% c("Auto-Selected", "Pre-selected")] <- 1
      df$Odds_MC[df$Gender == gender & df$SelectionStatus %in% c("Auto-Selected", "Pre-selected")] <- 1
      df$Odds_Exact[df$Gender == gender & df$SelectionStatus == "Removed"] <- 0
      df$Odds_MC[df$Gender == gender & df$SelectionStatus == "Removed"] <- 0
    }

    df
  })

  get_display_odds <- function(df) {
    method <- input$odds_method
    if (method %in% c("mc1000", "mc10000")) df$Odds_MC else df$Odds_Exact
  }

  # --- Guaranteed-entry snapshot (always-on, cheap -- no projection needed) ---
  output$autoSnapshot <- renderText({
    if (input$auto_at == "none") return("No automatic-entry guarantee is active.")
    threshold <- as.numeric(input$auto_at)
    df <- processed_data()
    elig_m <- sum(df$Gender == "Male" & df$SelectionStatus == "Auto-Selected")
    elig_w <- sum(df$Gender == "Female" & df$SelectionStatus == "Auto-Selected")
    year_label <- sub("sim$", " (simulated)", input$year_select)
    sprintf(
      paste0("Guaranteed entry at %d+ prior losses, using %s data: %d men already qualify ",
             "(of %d men's lottery spots), %d women already qualify (of %d women's lottery spots)."),
      threshold, year_label, elig_m, input$Nm, elig_w, input$Nw
    )
  })

  # --- Waitlist priority (Caleb's top-of-waitlist rule) ---
  waitlist_mc <- reactive({
    req(input$wl_rule != "none")
    df <- processed_data()
    out <- list()
    for (g in c("Female", "Male")) {
      n_target <- if (g == "Female") input$Nw else input$Nm
      picks <- max(0, n_target - sum(df$Gender == g & df$SelectionStatus == "Auto-Selected"))
      d <- df[df$Gender == g & df$SelectionStatus == "Lottery", ]
      res <- waitlist_priority_mc(d$tickets, d$Previous_Applications, picks, input$wl_rule,
                                  top_n = max(1, as.integer(input$wl_n)),
                                  min_apps = as.numeric(input$wl_min_apps))
      d$p_drawn <- res$p_drawn
      d$p_prio <- res$p_prio
      out[[g]] <- list(d = d, sizes = res$sizes)
    }
    out
  })

  output$wlSummary <- renderText({
    res <- waitlist_mc()
    lines <- sapply(c("Female", "Male"), function(g) {
      s <- res[[g]]$sizes
      sprintf("%-6s front-of-waitlist group: avg %.1f people (10th-90th pct %d-%d); about %.0f expected to start at Caleb's 75%%.",
              if (g == "Female") "Women" else "Men", mean(s),
              as.integer(quantile(s, 0.1)), as.integer(quantile(s, 0.9)), 0.75 * mean(s))
    })
    paste(lines, collapse = "\n")
  })

  wl_table <- function(g) {
    res <- waitlist_mc()
    res[[g]]$d %>%
      group_by(`Previous Apps` = Previous_Applications) %>%
      summarise(
        N = n(),
        `Drawn (%)` = round(100 * mean(p_drawn), 1),
        `Front of waitlist (%)` = round(100 * mean(p_prio), 1),
        `Drawn or front (%)` = round(100 * mean(p_drawn + p_prio), 1),
        .groups = "drop"
      ) %>%
      as.data.frame()
  }
  output$wlTableW <- renderTable(wl_table("Female"), digits = 1)
  output$wlTableM <- renderTable(wl_table("Male"), digits = 1)

  # Odds summary by previous applications. Odds describe the draw, so the
  # Avg/Min/Max columns cover only applicants actually in the lottery
  # (SelectionStatus == "Lottery"). Pre-selected, Auto-Selected (guaranteed-
  # entry rule) and Removed applicants are counted in their own columns
  # instead -- their hard-set 100% / 0% used to make Max Odds read ~100 in
  # nearly every row and skew the averages.
  avg_odds_table <- function(gender) {
    df <- assigned_data() %>% filter(Gender == gender)
    df$Display_Odds <- df[[display_odds_col()]]
    stat <- function(f, x) if (length(x) == 0) NA_real_ else round(f(x) * 100, 2)
    avg <- df %>%
      group_by(Previous_Applications) %>%
      summarise(
        `In Lottery` = sum(SelectionStatus == "Lottery"),
        `Avg Odds (%)` = stat(mean, Display_Odds[SelectionStatus == "Lottery"]),
        `Min Odds (%)` = stat(min,  Display_Odds[SelectionStatus == "Lottery"]),
        `Max Odds (%)` = stat(max,  Display_Odds[SelectionStatus == "Lottery"]),
        `Pre-selected` = sum(SelectionStatus == "Pre-selected"),
        `Auto-Selected` = sum(SelectionStatus == "Auto-Selected"),
        Removed = sum(SelectionStatus == "Removed"),
        .groups = "drop") %>%
      rename(`Previous Applications` = Previous_Applications)
    for (col in c("Pre-selected", "Auto-Selected", "Removed")) {
      if (all(avg[[col]] == 0)) avg[[col]] <- NULL  # only show categories in use
    }
    datatable(avg, options = list(dom = "t"), rownames = FALSE)
  }
  output$avgOddsW <- renderDT(avg_odds_table("Female"))
  output$avgOddsM <- renderDT(avg_odds_table("Male"))

  output$oddsW <- renderDT({
    df <- assigned_data() %>% filter(Gender == "Female")
    df$Display_Odds <- df[[display_odds_col()]]
    grouped <- df %>%
      group_by(tickets, Previous_Applications, k, SelectionStatus, Display_Odds) %>%
      summarise(N = n(), .groups = "drop") %>%
      mutate(
        tickets_char = formatC(round(tickets,2), format="f", digits=2),
        # Odds only mean something for applicants in the draw; Auto-Selected
        # and Removed rows show a dash rather than a hard-set 100 / 0.
        odds_percent = ifelse(SelectionStatus == "Lottery",
                              formatC(round(100 * Display_Odds,2), format="f", digits=2),
                              "\u2014")
      ) %>%
      arrange(as.numeric(tickets_char)) %>%
      select("Tickets" = tickets_char, "N" = N,
             "Previous Apps" = Previous_Applications,
             "Finishes (k)" = k,
             "Selection Status" = SelectionStatus,
             "Odds (%)" = odds_percent)

    datatable(grouped,
              options = list(
                dom = "tip",
                pageLength = 20,
                # Add styling to make font smaller
                initComplete = JS(
                  "function(settings, json) {",
                  "$(this.api().table().header()).css({'font-size': '12px'});",
                  "$(this.api().table().body()).css({'font-size': '11px'});",
                  "}"
                )
              ),
              rownames = FALSE)
  })

  output$oddsM <- renderDT({
    df <- assigned_data() %>% filter(Gender == "Male")
    df$Display_Odds <- df[[display_odds_col()]]
    grouped <- df %>%
      group_by(tickets, Previous_Applications, k, SelectionStatus, Display_Odds) %>%
      summarise(N = n(), .groups = "drop") %>%
      mutate(
        tickets_char = formatC(round(tickets,2), format="f", digits=2),
        # Odds only mean something for applicants in the draw; Auto-Selected
        # and Removed rows show a dash rather than a hard-set 100 / 0.
        odds_percent = ifelse(SelectionStatus == "Lottery",
                              formatC(round(100 * Display_Odds,2), format="f", digits=2),
                              "\u2014")
      ) %>%
      arrange(as.numeric(tickets_char)) %>%
      select("Tickets" = tickets_char, "N" = N,
             "Previous Apps" = Previous_Applications,
             "Finishes (k)" = k,
             "Selection Status" = SelectionStatus,
             "Odds (%)" = odds_percent)

    datatable(grouped,
              options = list(
                dom = "tip",
                pageLength = 20,
                # Add styling to make font smaller
                initComplete = JS(
                  "function(settings, json) {",
                  "$(this.api().table().header()).css({'font-size': '12px'});",
                  "$(this.api().table().body()).css({'font-size': '11px'});",
                  "}"
                )
              ),
              rownames = FALSE)
  })

  # --- Fractions / averages of applicant characteristics (selected year) ---
  output$statsTitle <- renderText({ "Observed Applicant Stats" })

  output$avgAppsStats <- renderText({
    df <- base_data()
    if (is.null(df) || nrow(df) == 0) return("Average previous applications: n/a")
    sprintf("Average previous applications: %.1f", mean(df$Previous_Applications, na.rm = TRUE))
  })

  output$avgFinishesStats <- renderText({
    df <- base_data()
    if (is.null(df) || nrow(df) == 0) return("Average weighted finishes (k): n/a")
    sprintf("Average weighted finishes (k): %.2f", mean(df$k, na.rm = TRUE))
  })

  output$volunteerStats <- renderText({
    df <- base_data()
    if (is.null(df) || nrow(df) == 0) return("Volunteer points used: n/a")
    frac <- mean(ifelse(is.na(df$Volunteer_Points), 0, df$Volunteer_Points) > 0)
    sprintf("Volunteer points used: %.1f%%", frac * 100)
  })

  output$trailworkStats <- renderText({
    df <- base_data()
    if (is.null(df) || nrow(df) == 0) return("Extra trailwork used: n/a")
    frac <- mean(ifelse(is.na(df$Extra_Trailwork_Points), 0, df$Extra_Trailwork_Points) > 0)
    sprintf("Extra trailwork used: %.1f%%", frac * 100)
  })



  # --- Expected picks by previous applications (bar) ---
  output$histW <- renderPlot({
    df <- assigned_data() %>% filter(Gender == "Female")
    df$Display_Odds <- df[[display_odds_col()]]
    df <- df %>% group_by(Previous_Applications) %>% summarise(ExpectedPicks = sum(Display_Odds, na.rm = TRUE))
    ggplot(df, aes(x = factor(Previous_Applications), y = ExpectedPicks)) +
      geom_col(fill = "#B7822E") +
      labs(x = "Previous Applications", y = "Expected # Picked", title = "Women") +
      theme_minimal()
  })

  output$histM <- renderPlot({
    df <- assigned_data() %>% filter(Gender == "Male")
    df$Display_Odds <- df[[display_odds_col()]]
    df <- df %>% group_by(Previous_Applications) %>% summarise(ExpectedPicks = sum(Display_Odds, na.rm = TRUE))
    ggplot(df, aes(x = factor(Previous_Applications), y = ExpectedPicks)) +
      geom_col(fill = "#2270AE") +
      labs(x = "Previous Applications", y = "Expected # Picked", title = "Men") +
      theme_minimal()
  })


  # --- Expected picks by weighted finishes (k) (bar) ---
  output$finHistW <- renderPlot({
    df <- assigned_data() %>% filter(Gender == "Female")
    df$Display_Odds <- df[[display_odds_col()]]
    df <- df %>% group_by(k) %>% summarise(ExpectedPicks = sum(Display_Odds, na.rm = TRUE))
    ggplot(df, aes(x = factor(k), y = ExpectedPicks)) +
      geom_col(fill = "#E1B882") +
      labs(x = "Weighted Finishes (k)", y = "Expected # Picked", title = "Women") +
      theme_minimal()
  })

  output$finHistM <- renderPlot({
    df <- assigned_data() %>% filter(Gender == "Male")
    df$Display_Odds <- df[[display_odds_col()]]
    df <- df %>% group_by(k) %>% summarise(ExpectedPicks = sum(Display_Odds, na.rm = TRUE))
    ggplot(df, aes(x = factor(k), y = ExpectedPicks)) +
      geom_col(fill = "#9EC6F5") +
      labs(x = "Weighted Finishes (k)", y = "Expected # Picked", title = "Men") +
      theme_minimal()
  })

  # oddsDistW / oddsDistM: this plot's whole purpose is to sanity-check
  # calc_lottery_odds() (the mean-field "exact" formula) against
  # simulate_odds() (Monte Carlo) -- two different ways of computing the SAME
  # probabilistic quantity, "chance of being drawn given your ticket count."
  # Both methods only ever produce a number for applicants who actually
  # compete in the draw, i.e. SelectionStatus == "Lottery" -- see
  # assigned_data() above, where Odds_Exact/Odds_MC are computed by
  # calc_lottery_odds()/simulate_odds() ONLY over idx <- which(... &
  # SelectionStatus == "Lottery").
  #
  # BUG (found 2026-10-13, see ANALYSIS_LOG.md): this used to plot the WHOLE
  # assigned_data() for the gender, with no SelectionStatus filter at all.
  # assigned_data() also hard-sets Odds_Exact <- 1 / Odds_MC <- 1 for every
  # "Auto-Selected" row (2026 preselects, unconditionally whenever 2026 data
  # is loaded -- not gated on any slider; PLUS anyone qualifying under the
  # "Guaranteed-entry rule" (auto_at) selector when one is active) and
  # Odds_Exact <- 0 / Odds_MC <- 0 for every "Removed" row (the "disallow
  # first-time zero-finish applicants" checkbox). None of those 1s/0s come
  # from the draw at all -- they're categorical overrides that bypass
  # calc_lottery_odds()/simulate_odds() entirely -- but with no filter they
  # got plotted in the exact same "Direct"/"Monte Carlo" series as the real
  # calculated points, at whatever (often perfectly ordinary) ticket count
  # that applicant's profile happened to produce. That's what made it look
  # like "an unexpectedly large number of Monte Carlo points piling up at
  # 100%": e.g. with the 3rd-try guarantee active on 2026 men, 17% of all
  # plotted points were hard-set to 100% this way, overlapping the SAME
  # ticket range as genuinely-drawn applicants (median ticket count of the
  # auto-selected group was actually close to the lottery pool's own
  # median) -- nothing to do with having an enormous ticket count. Verified
  # this is the whole story and not an odds-math problem: restricting to
  # real Lottery-status applicants, calc_lottery_odds() and simulate_odds()
  # agree closely and the highest odds anyone legitimately reaches under the
  # 2026 default formula/picks is ~72%, not near 100%.
  #
  # Fix: filter to SelectionStatus == "Lottery" before plotting, so this
  # chart only ever shows points where Odds_Exact/Odds_MC are actually
  # outputs of the two draw-probability calculations being compared. A
  # caption reports how many applicants were excluded as a reminder that
  # they exist (guaranteed in, or removed) -- they just don't belong on a
  # chart about how the probabilistic draw treats ticket counts.
  output$oddsDistW <- renderPlot({
    df_all <- assigned_data() %>% filter(Gender == "Female")
    df <- df_all %>% filter(SelectionStatus == "Lottery")
    n_excluded <- nrow(df_all) - nrow(df)
    caption <- if (n_excluded > 0) {
      sprintf("%d of %d women excluded (guaranteed in or removed by a discrete rule, not drawn)",
              n_excluded, nrow(df_all))
    } else NULL
    ggplot() +
      geom_jitter(data = df, aes(x = tickets, y = Odds_Exact, color = "Direct"), width = 0.1, height = 0) +
      geom_jitter(data = df, aes(x = tickets, y = Odds_MC, color = "Monte Carlo"), width = 0.1, height = 0) +
      scale_color_manual(values = c("Direct" = "#2270AE", "Monte Carlo" = "#B7822E")) +
      scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
      labs(x = "Tickets", y = "Odds", color = "Method",
           title = "Women: Ticket vs Odds (Both Methods)",
           subtitle = "Lottery-eligible applicants only -- excludes guaranteed/removed applicants",
           caption = caption) +
      theme_minimal()
  })

  output$oddsDistM <- renderPlot({
    df_all <- assigned_data() %>% filter(Gender == "Male")
    df <- df_all %>% filter(SelectionStatus == "Lottery")
    n_excluded <- nrow(df_all) - nrow(df)
    caption <- if (n_excluded > 0) {
      sprintf("%d of %d men excluded (guaranteed in or removed by a discrete rule, not drawn)",
              n_excluded, nrow(df_all))
    } else NULL
    ggplot() +
      geom_jitter(data = df, aes(x = tickets, y = Odds_Exact, color = "Direct"), width = 0.1, height = 0) +
      geom_jitter(data = df, aes(x = tickets, y = Odds_MC, color = "Monte Carlo"), width = 0.1, height = 0) +
      scale_color_manual(values = c("Direct" = "#2270AE", "Monte Carlo" = "#B7822E")) +
      scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
      labs(x = "Tickets", y = "Odds", color = "Method",
           title = "Men: Ticket vs Odds (Both Methods)",
           subtitle = "Lottery-eligible applicants only -- excludes guaranteed/removed applicants",
           caption = caption) +
      theme_minimal()
  })

  ## -------------------------------------------------------------------------
  ## Multi-year projection (Men's pool). See lottery_projection.R for the
  ## engine and its documented assumptions/limitations. Wrapped in
  ## eventReactive()s tied to the "Run multi-year projection" button (rather
  ## than plain reactive()s) so the projection -- an 8-year loop -- doesn't
  ## re-run on every slider tick, per CLAUDE.md's guidance to keep things
  ## fast on a RAM-limited machine.
  ## -------------------------------------------------------------------------

  # seed_groups_for_projection(): collapses this year's real applicant data
  # (men only) down to (n, k, s, N) group counts -- the input format
  # project_pool() expects.
  seed_groups_for_projection <- function() {
    df <- base_data() %>% filter(Gender == "Male")
    # Preselects (2026 only) have a guaranteed spot unrelated to the ticket
    # formula and don't compete in the lottery draw -- see the same
    # exclusion in processed_data(). Keeping them out here too means the
    # projection's pool matches what the main odds tables actually show.
    if ("Status" %in% names(df)) df <- df %>% filter(Status != "preselect")
    df %>%
      transmute(n = Previous_Applications, k = k, s = service) %>%
      group_by(n, k, s) %>%
      summarise(N = n(), .groups = "drop")
  }

  # Projects the CURRENTLY SELECTED formula/guarantee-rule combination
  # forward, to see whether/when it becomes oversubscribed.
  auto_tier_projection <- eventReactive(input$runProjection, {
    seed <- seed_groups_for_projection()
    growth <- as.numeric(input$growth_rate) / 100
    auto_at <- if (input$auto_at == "none") Inf else as.numeric(input$auto_at)
    formula_fn <- build_app_formula(input$formula_family, input$exp, input$mult, input$odds_toggles)
    project_pool(seed, formula_fn, n_picks = input$Nm, years = input$years_to_project,
                 growth = growth, auto_at = auto_at, pool = "M")
  })

  # Projects the THREE formulas still under discussion (2026-12-03): the
  # 2026 production formula, Boosted at b = 2 (Garret's preset) and Boosted
  # at b = 3 (Caleb's preset) -- fixed, independent of the sidebar's
  # formula settings, so the chart always shows the same comparison.
  # (Until 2026-12-03 this compared current vs pure-power 3^(n+k) / 4^(n+k)
  # from the September analysis, and fed all three the k and service values
  # computed for whichever family the sidebar had selected.) Each formula
  # gets its OWN k and service terms from the raw data here. The pool,
  # previous applications, lottery spots and growth are the sidebar's.
  seed_groups_for_formula <- function(family, preset = NULL) {
    df <- base_data() %>% filter(Gender == "Male")
    if ("Status" %in% names(df)) df <- df %>% filter(Status != "preselect")
    if (family == "current") {
      k <- derive_k_from_finishes(df$Previous_Finishes, 3, 0.5, k_cap = 1.5)
      s <- df$Volunteer_Points + df$Extra_Trailwork_Points
    } else {
      k <- derive_k_boosted(df$Previous_Finishes, preset$f1, preset$f2, preset$f3)
      v_prior <- if (all(c("First_Name", "Last_Name") %in% names(df))) {
        prior_volunteer_boost(df$First_Name, df$Last_Name,
                              suppressWarnings(as.integer(input$year_select)),
                              preset$v_per_shift, preset$v_year_cap,
                              runner_id = df$runner_id, dormancy = isTRUE(input$dormancy_reset))
      } else 0
      s <- apply_service_toggles(df$Volunteer_Points, df$Extra_Trailwork_Points, character(0), "boost",
                                 v_per_shift = preset$v_per_shift, v_year_cap = preset$v_year_cap,
                                 v_cap = preset$v_cap, t_per_hour = preset$t_per_hour,
                                 t_cap = preset$t_cap, v_prior = v_prior)
    }
    tibble(n = df$Previous_Applications, k = k, s = s) %>%
      group_by(n, k, s) %>% summarise(N = n(), .groups = "drop")
  }
  convergence_projection <- eventReactive(input$runProjection, {
    growth <- as.numeric(input$growth_rate) / 100
    horizon <- min(5, input$years_to_project)
    specs <- list(
      "Original (2026): 2^(n+k+1) + 2 ln(v+t+1)" =
        list(f = build_ticket_formula("current", exp_val = 2, mult_val = 2), family = "current"),
      "Boosted, b = 2 (Garret): 2^n (1+f+v+t)" =
        list(f = build_ticket_formula("boost", exp_val = 2), family = "boost", preset = boost_presets$garret),
      "Boosted, b = 3 (Caleb): 3^n (1+f+v+t)" =
        list(f = build_ticket_formula("boost", exp_val = 3), family = "boost", preset = boost_presets$caleb)
    )
    lapply(specs, function(sp) {
      proj <- project_pool(seed_groups_for_formula(sp$family, sp$preset), sp$f,
                           n_picks = input$Nm, years = input$years_to_project,
                           growth = growth, auto_at = Inf, pool = "M")
      persistent_rookie_path(proj, horizon = horizon)
    })
  })

  output$autoTierTable <- renderTable({
    if (input$auto_at == "none") {
      return(data.frame(Note = "Pick a guaranteed-entry rule in the sidebar to see this projection."))
    }
    proj <- auto_tier_projection()
    proj$yearly %>%
      transmute(
        `Years from now` = year,
        `Projected men's pool` = round(pool_size),
        `Already past the guarantee threshold` = round(auto_eligible),
        `Their share of men's slots` = sprintf("%.0f%%", pct_of_slots)
      )
  })

  output$autoTierPlot <- renderPlot({
    if (input$auto_at == "none") return(NULL)
    proj <- auto_tier_projection()
    ggplot(proj$yearly, aes(x = year, y = pct_of_slots)) +
      geom_line(color = "#B7822E", linewidth = 1) +
      geom_point(color = "#B7822E", size = 2) +
      geom_hline(yintercept = 100, linetype = "dashed", color = "red") +
      labs(x = "Years from now", y = "% of men's slots used by the guaranteed tier alone",
           title = "When does this guarantee become oversubscribed? (red line = 100%)") +
      theme_minimal()
  })

  output$convergencePlot <- renderPlot({
    paths <- convergence_projection()
    dd <- bind_rows(lapply(names(paths), function(nm) paths[[nm]] %>% mutate(formula = nm)))
    ggplot(dd, aes(x = year_of_applying, y = cum_in, color = formula)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
      labs(x = "Years of persistently applying", y = "Cumulative chance of getting in",
           title = "Persistent first-timer, men's pool",
           color = "Formula") +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
