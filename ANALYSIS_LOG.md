# Analysis log

Running notes on the lottery-redesign analysis. Newest entry first.

---

## 2026-12-03 (5) — Projection chart now compares the formulas still in play

The Multi-Year Projection's "Does a steeper formula actually get people in
faster?" chart was still the September comparison: current vs pure-power
`3^(n+k)` / `4^(n+k)` (no service credit), neither of which is being
considered any more. It also fed all three formulas the k and service
values computed for whichever family the sidebar had selected. It now
projects Original (2026), Boosted b=2 (Garret's preset) and Boosted b=3
(Caleb's preset), each with its own k and service terms from the raw
data. It's independent of the sidebar's formula settings; the pool,
lottery spots and growth still come from the sidebar.

Persistent first-timer (no finishes or service), men, 2026 pool, 96
lottery spots, 25% growth, `lottery_projection.R`'s lite projection (no
call-ups, no dormant reservoir, so lower than `cohort_sim.R`). Cumulative
chance of having been drawn:

| Year of applying | 1 | 2 | 3 | 4 | 5 |
|---|---|---|---|---|---|
| Original | 3.8 | 10.1 | 19.5 | 32.5 | 49.1 |
| Boosted b=2 | 3.7 | 9.9 | 19.2 | 32.1 | 48.8 |
| Boosted b=3 | 2.6 | 8.5 | 20.4 | 41.6 | 71.5 |

b=2 Boosted is nearly indistinguishable from Original for this person.
b=3 costs about 1 point in years 1-2 and pays off from year 4 (+9 and
+22 points). `pure_power` remains in `lottery_projection.R` but the app no
longer uses it.

## 2026-12-03 (4) — The 3-years-away reset already exists for n

Garret: Caleb's "3 straight years without applying" reset applies to
previous applications generally, not just volunteering (the 12-03 (2)
checkbox implied the latter). While implementing it, found that
**production already does this to n.** Comparing each year's system
`Previous_Applications` with the panel's `gap_since_last` (years since
the last application), for applicants with panel prior apps > 0:

| gap (years since last app) | 1 | 2 | 3 | 4+ |
|---|---|---|---|---|
| 2026: system n = 0 | 1 of 310 | 1 of 62 | 0 of 19 | 16 of 16 |
| 2025: system n = 0 | 13 of 248 | 1 of 34 | 0 of 10 | 11 of 12 |
| 2024: system n = 0 | 2 of 159 | 0 of 31 | 2 of 13 | 5 of 5 |

Gap 4 = 3 skipped years. Two skipped years (gap 3) keeps n, and 3+
skipped years zeroes it, with one exception in 2025. CLAUDE.md's domain
fact was updated to say so. Garret was unaware it was already being
done, and dropping it altogether is now on the table.

App change: the checkbox moved to Discrete Rules as "Reset previous
applications (and banked volunteering) after 3 straight years without
applying". It works under both formulas. **It's an option only: the
team hasn't decided (Garret), so it's off by default and no formula or
preset turns it on.** Also: "Drop log and +1" is now offered only under
Original; Boosted has no log term, so the option did nothing there.
`dormancy_prev_apps()` caps n at the number of applications since the
latest 3+-year gap, using the panel's application history from 2020 on.
Because production already does this, it only changes the system's
misses: 4 applicants in 2026 (e.g. applied 2020-21, away 2022-24, back
2025, still at n = 3 in 2026) and 1 in 2025. Odds still sum to 96/114.
`intro.md` now lists both resets. (An earlier count in conversation, "24
2026 applicants affected", was wrong: it used panel prior apps rather
than the system's n.)

## 2026-12-03 (3) — 2026 race results added to the panel

Closes the "data gap" from the 2026-12-03 entry. The lottery site's
`getOfficialDrawing?lottery_id=2026-high-lonesome-100&withRunners=true`
now carries each runner's `results` list (race_id, year, result
finished/dnf, finish_time), including 2026. Checked against the panel
first: for 2026 applicants, the backend's 2021-2025 starts agree with the
panel's `ran` for every runner-year (28/35/47/87/135 rows, 0
disagreements). All 240 people who started in 2026 (173 finished, 67 DNF)
are in the panel's 2026 rows. Only `ran`/`result` for those 240 rows
changed; no other fields were copied. (Public alternative for
cross-checking: opensplittime.org's 2026-high-lonesome-100 event.)

2026 starters by status:

| | drawn | pre-select | waitlist call-ups |
|---|---|---|---|
| Men | 71 of 96 (74%) | 19 of 29 | 26 |
| Women | 95 of 114 (83%) | 9 of 11 | 20 |

Men's drawn no-show rate (26%) is above the ~20% norm, and women's
call-ups (20) are below the usual ~28. Nothing in the repo uses 2026 `ran`
yet: `cohort_sim.R` and the app's finish reconstruction read only years
before 2026. The app's volunteer reset will use it once real 2027
applicant data is loaded.

## 2026-12-03 (2) — Dashboard: lottery spots, volunteer resets, Caleb defaults

**Nm/Nw had silently become total race spots.** Garret's intent was
always lottery spots (the old 95/103 defaults were 2025's lottery draws:
94 M / 103 F drawn, 27 pre-selects separate). Since July 2025 the app
subtracted guaranteed-entry ("Auto-Selected") people from Nm/Nw, which is
correct. On 2026-10-13 (`fc2f5f4`) the 2026 pre-selects were given the
same label to keep them out of the draw, so they were subtracted too. On
2026 data the odds tables drew **66 M / 92 F instead of 96 / 114**, while
the Multi-Year Projection treated Nm as lottery spots. The 2026-10-13 log
note claiming "lottery-only" described the intent, not the behaviour.
**The 2026-11-05 odds summary sent to Caleb used 66/92.** Production
formula, mean odds by previous apps, 66/92 vs 96/114:
- Men 0-4: 4.2/8.1/15.3/27.4/52.7% vs 6.3/11.9/22.1/38.2/67.6%
- Women 0-2: 27.1/43.2/67.7% vs 33.8/52.4/77.3%

The 12-02 and 12-03 tables were done in scratch scripts at 96/114 and
are unaffected.

Fix: pre-selects get their own status "Pre-selected" (out of the draw,
not subtracted). Nm/Nw are labelled lottery spots, default 96/114, and
reset on Data Year change to that year's actual draws (panel) or, for
simulated years, 121/139 (Caleb's 300 cap minus 2026-sized pre-selects).

**Volunteer accumulation now applies resets.** Yearly files are linked
to `runner_id` by same-year name match against `lottery_panel.csv`
(97-100% per year), so name changes no longer break history. Banked v
counts only years after the person's last race start (panel `ran`,
2021-2025) and, with a new checkbox, after any gap of 3+ years without
applying (superseded: see 2026-12-03 (4)). On 2026 at Caleb's 0.125/shift: 65 applicants
had banked v before and 40 after; 29 people lose some, and total banked
v falls 46.8 to 24.4. The dormancy reset changes no one's banked v on
2026: none of the applicants returning after a long gap had any. Missed-trailwork-deadline reset not
modelled (no data).

**Caleb defaults:** Boosted opens at b = 3 with his f/v/t values (the
shared base slider returns to 2 for Original). The waitlist rule defaults
to the agreed wording ("years", N = 15, 4+ previous apps = "at least 5
applications"). Checked with `shiny::testServer`: odds sum to 96/114 on
2026 under both formulas. The Data-Year-driven Nm/Nw update isn't
exercised by testServer.

## 2026-12-03 — Garret's reply to Caleb: positions taken

These are Garret's positions in his draft reply to Caleb's counter-proposal
(see 2026-12-02 below). Caleb hasn't responded yet, so none of this is final.

- **b = 3: agreed.** Rationale: it makes the lottery more like a queue,
  clears out long-time applicants, and shortens the unlucky tail. b = 2
  (Garret's earlier proposal) is dropped. Further analysis uses Caleb's
  formula at 25%/yr growth only.
- **n definition:** Caleb's "applications including this year" accepted,
  flagged as a terminology change only. Production n is *previous*
  applications, and the old `2^(n+k+1)` +1 made it equivalent. In
  `b^n * (...)` the shift multiplies everyone's tickets equally, so odds
  are unchanged. Any published rule must say which n it means.
- **F (renamed from K):** agreed. 1 / 0.5 / 0.25 for 3+ finishes.
- **V:** Garret notes that at 0.10-0.15 per shift it takes about 7-10
  shifts to reach the 1/yr maximum, so it doesn't really prevent the
  burnout Caleb raised. Suggested fix: lower the yearly maximum or make
  each shift worth more. (Not raised in the email: V has no lifetime cap,
  so several years of maximum volunteering can outweigh a year of applying.)
- **T:** fine as proposed. Garret floats a 40-hour cap "to keep units
  simple." Still to clarify: at 0.01/h that means a maximum of 0.4, or
  0.0125/h to keep 0.5.
- **Reset after 3 years of not applying:** Garret sees little advantage
  either way and asked Caleb for his reasoning.
- **No reset, no credit (decline a draw, decline a waitlist offer,
  withdraw):** Garret thinks it's generous. Fine for late waitlist offers,
  but declining after being picked lets people enter the Bear lottery
  (same day) and the Crazy lottery (Dec 31) with no penalty. Some may
  register and then drop, depending on the refund policy. Possible fix
  (suggested, not in the email): no-reset-no-credit only before a set
  date.
- **Waitlist rule, threshold 5 applications (not 4):**

  > We will use the top spots on the waitlist to try and help those who
  > have applied and been unlucky several times in a row. Specifically,
  > after the lottery in each pool, up to 15 applicants who were not drawn
  > and have at least 5 applications (as counted in the ticket formula,
  > since their last reset) move to the front of the waitlist. They're
  > ordered by number of applications, then by tickets. Ties are broken
  > randomly. If fewer than 15 qualify, these spots will return to the
  > regular waitlist, and the waitlist draw proceeds to draw to full
  > capacity.

  Reasoning (Garret's): under b = 3 the formula and the weighted waitlist
  draw do the real work. This is a catch-all for the very unlucky, not a
  rule meant to fill 15 spots every year. Expected effect, 2027 simulated
  (25%): 5th+-timers are about 94% drawn, so roughly 1 man qualifies most
  years. At threshold 4 the 15 spots would always fill. A persistent
  applicant using 2027's odds by application number is in by the 4th try
  about 75% of the time, and by the 5th about 98%. The rule grows on its
  own if odds slip as the pool grows. Revisit the threshold if b is ever
  lowered toward 2.
- **Context for the threshold:** in the real 2026 men's pool (production
  formula), 3 of 5 men on their 5th application and 21 of 28 on their 4th
  weren't drawn. 12 of those 21 got no waitlist spot.

**Data the lottery site would need** (Claude's suggestion to include in
the email): shift categories, trailwork hours, volunteering across all
Freestone events, and last-application year for the dormancy reset. None
are in today's export.

**Data gap found (filled in 2026-12-03 (3)):** `lottery_panel.csv` had `ran = FALSE` for every 2026
row, including all 96 drawn men. 2026 race results were never added, so
2026 waitlist call-ups can't be checked. It needs a rebuild from the site.

## 2026-12-02 — First look at Caleb's counter-proposal (b=3, waitlist options)

Caleb replied to Garret's Boosted email with: `3^n * (1+f+v+t)`, n = apps
*including* this year (a pure rescale vs 2^(n_prev+1)), f = 1/.5/.25 (3+),
v = David's per-shift category points (0.10-0.15 base + 0.05-0.10 add-ons),
max 1/yr across all Freestone events, cumulative to reset with no lifetime
cap; t = 0.01/hr, max 0.5, resets yearly. New resets: start the race, miss
trailwork deadline, 3 straight years not applying. Declining a draw or
waitlist offer, or withdrawing: no n increase, no reset. Race cap 2027 =
300 (so 150/pool -- answers the old "is 125/pool the race size" item);
waitlist starters average ~21% of cap, ~32/pool projected for 2027.

Quick static check on the real 2026 pool (scratch `caleb.R`, not
committed; picks 96 M / 114 F; service terms use the old Boosted v/t
mapping because we have no shift categories or hours):

| Men, apps incl. this yr | people | Current | Garret b=2 | Caleb b=3 |
|---|---|---|---|---|
| 1 | 567 | .06 | .06 | .04 |
| 2 | 208 | .12 | .12 | .11 |
| 3 | 99 | .22 | .23 | .30 |
| 4 | 27 | .38 | .40 | .64 |
| 5 | 5 | .68 | .78 | .99 |

Women: n=1 .34/.34/.32, n=2 .52/.54/.65, n=3 (3 people) .77/.79/.96.

Waitlist options under b=3 (2000 Monte Carlo draws):
- Option B (highest remaining n, n>=3): men's tier is n=4 94% of the time,
  6-12 people (10th-90th percentile). Never >=20. Women: almost never
  triggers (median 0) because there are almost no n>=3 women.
- Option A (top 15 by tickets): men median 2 people tied at 15th place
  (90th pct 12); women median 15 tied, since most of the left-over women
  are n=2 with identical tickets. Ties can be broken by the random draw
  order that already exists.

Static, single pool -- b=3's multi-year effect on the backlog needs
`cohort_sim.R`.

**Dashboard update (same day, Garret: "add Caleb's rules"):** `app.R`'s
Boosted family now has:
- "Load a proposal" buttons: Garret's (b=2, f 1/.5/.1, 0.25/vol shift,
  1/64 per trailwork hour) and Caleb's (b=3, f 1/.5/.25, 0.125/shift,
  0.01/hour). Both: volunteer max 1/yr, no lifetime cap, trailwork max
  0.5.
- Service sliders in direct units (boost per volunteer shift, per-year
  cap, lifetime cap with 10 = none, boost per trailwork hour), replacing
  the old "points per +1" scales. Trailwork points in the data are
  8-hour days (2026 values are multiples of 1/16-1/32 of 8 h, e.g. 0.5625
  = 4.5 h), so hours = points x 8.
- Volunteering accumulates across years (checkbox, on by default) using
  the name-matched 2022-2026 history at startup, each year capped first.
  Simulated years have no names, so they use single-year volunteering.
  Default behaviour changed: Boosted used to be single-year v with a
  lifetime cap of 2.
- Waitlist priority rule (works with either formula): None / top N by
  tickets with a minimum previous-apps floor (option A; floor 0 = as
  Caleb wrote it) / highest remaining apps tier (option B). Ties at the
  cutoff are broken by draw order. 1,000-draw Monte Carlo per pool; shows
  group size and drawn / front-of-waitlist / combined % by previous apps.
- David's per-category shift values and add-ons, the new reset rules
  (3-year dormancy, decline = no credit), and Freestone-wide volunteering
  are NOT modelled: there's no data for them, and the resets only matter
  across years.

Checked headlessly with `shiny::testServer` (scratch `test_app.R`): odds
sum to picks, Original still reproduces 2026 production tickets exactly,
and 2025/simulated years load. Caleb preset + top-15 (min 2 prev apps) on
2026 men: 4th-timers 64% drawn + 36% front of waitlist = ~100%; the group
always fills 15, so about 11 starters. Women: the group is almost always
empty, because only 3 women have 2+ previous apps.

**Top-N by b, 2026 men, min 2 prev apps (scratch `wl3.R`).** Shown as
average number of 3rd-timers / 4th-timers / 5th+-timers in the front
group, then 4th-timers' chance of being drawn or at the front:

| | N=10 | N=15 | N=20 |
|---|---|---|---|
| b=2, group makeup | 4.6 / 4.3 / 1.1 | 6.1 / 7.8 / 1.1 | 7.4 / 11.5 / 1.1 |
| b=2, 4th-timers drawn or front | 56% | 69% | 83% |
| b=3, group makeup | 1.4 / 8.5 / 0.1 | 5.3 / 9.6 / 0.1 | 10.3 / 9.7 / 0.1 |
| b=3, 4th-timers drawn or front | 96% | 100% | 100% |

Ranking by tickets lets boosted 3rd-timers beat unboosted 4th-timers.
That happens much more at b=2, where one finish is worth one year. At b=3
the rule puts 4th-timers at about 100% in today's pool.

**Garret's wording on the simulated 2027 pools.** The rule: up to 15 per
pool, most previous apps first, then tickets, ties by draw order. Added to
`app.R` as waitlist rule "years". Setup: `synthetic_2027_g{10,25,30}`
pools, 121 M / 139 F lottery picks (cap 300 = 150 per pool, minus
2026-sized preselects), 2,000 draws each (scratch `wl2027.R`). Volunteering
is single-year here because simulated pools have no names. 2027 has more
long-waiters than 2026: about 47 men on their 4th application (27 in
2026) and 14 on their 5th or later (5 in 2026). For men, the group is
always full with 15 under every setting, and the cutoff (2 vs 3 previous
apps) makes no difference, because 4th- and 5th-timers alone fill it.

| Men, 25% growth | 1st | 2nd | 3rd | 4th | 5th+ |
|---|---|---|---|---|---|
| b=2 drawn | 6 | 11 | 20 | 36 | 63 |
| b=2 drawn or front | 6 | 11 | 20 | 59 | 100 |
| b=3 drawn | 3 | 10 | 26 | 61 | 94 |
| b=3 drawn or front | 3 | 10 | 26 | 91 | 100 |

The 10% and 30% growth runs are within a few points of these; growth
mostly hits first-timers. Women: a cutoff of 3 previous apps moves no one,
and a cutoff of 2 moves 1-5 women.

**Garret's direction (end of day):** the working design is now **Caleb's
3^n formula** (f, v, t may still be adjusted), not base 2. Evaluate at
**25%/yr growth only**, the observed trend. Bottom line, 2027 simulated,
b=3 + front-of-waitlist rule (up to 15 per pool, 3+ previous apps):
- Men: 1st-5th+ application drawn 3 / 10 / 26 / 61 / 94%. Drawn or at the
  front: 3 / 10 / 26 / 91 / 100%.
- Women: drawn 23 / 50 / 86% for 1st-3rd application. The front group is
  empty.

The dashboard still has both presets and all three growth rates; Garret
is publishing it as-is. The waitlist version (years-first vs.
tickets-only, cutoff wording) isn't settled. That's a result
of the math, not a stated guarantee. Garret: intro.md's "no guarantees"
line isn't a constraint to design around.

## 2026-11-05 — Email-shareable Current-vs-New odds summary for Caleb

Garret wanted a plain-language Current (production) vs. New (Boosted)
odds comparison he could send Caleb directly, at each formula's dashboard
defaults on the real 2026 pool. Built as a one-off artifact (not part of
the app): `https://claude.ai/artifact/7qFVp9FexoBdZ8pDM9p4XU`.

**Group selection:** started from three thin-sample profiles (no boosts,
exactly 2 finishers, exactly 3-shift volunteers -- 9 to 14 people each),
then redone per Garret's request at larger, more representative groups:
"no boosts" (0 finishes, 0 cumulative volunteer, 0 this-year trailwork --
967 people), "already finishers" (any raw finish count, bucketed 1/2/3+ --
110 people), "volunteers" (any cumulative volunteer credit, bucketed by
size -- 134 people, 11.0% of the pool), "did trailwork this year" (any
this-year trailwork credit, bucketed by size -- 58 people, 4.8%). Shown by
years-applying out to 4 (not 3), since a formula change can't move every
applicant down -- some have to gain to balance the pool's fixed pick count.

**Important correction caught by Garret:** v (volunteer) and t (trailwork)
are NOT both single-year-only in the New/Boosted formula -- only t resets
each year; v is cumulative across years until the applicant draws in. The
first draft of this summary used 2026's own `Volunteer_Points` for both
formulas' service term, which is correct for Current (production has
always been single-year) but wrong for New's v. Re-derived v using the
same cross-year name-matched cumulative total `odds_shift_comparison.R`
already builds (2022-2026), confirming the design intent already logged in
2026-11-02 (4). t stays single-year for both formulas. Scratch scripts:
`odds_summary.R` -> `odds_summary2.R` (group refinement) ->
`odds_summary3.R` (final, cumulative-v fix) -- all in session scratch, not
committed to the repo.

**Zero-sum check (Garret's prompt: "ALL odds can't go down, somebody's have
to go up?"):** confirmed exactly -- within each pool, `sum(New_Odds) ==
sum(Current_Odds) == that pool's pick count` (66 M / 92 F lottery picks
after the 2026 preselects, at default Nm=95/Nw=103). Men's total odds*100
shift is -284.1 among the "no boosts" baseline, offset by +284.1 across the
other groups combined; women's is the mirror (+42 / -42). Reported in the
artifact alongside the group tables.

Also updated `README.md` with a direct link to the deployed app
(`https://garretchristensen.shinyapps.io/LotteryDesign/`), now that it's
published to shinyapps.io.

No change to Garret's earlier decision pending here -- this is a
communication artifact for Caleb, not a new recommendation.

## 2026-11-02 (4) — Odds shift, Original vs Boosted, on the real 2026 pool

Garret asked for a summary of how draw odds shift between today's production
formula ("Original") and "Boosted" at its dashboard defaults (b=2; k from
the bonus-per-finish lookup 1/0.5/0.1; v = cumulative volunteer shifts / 4,
capped +2; t = this year's trailwork shifts / 8, capped +0.5). New script:
`odds_shift_comparison.R`.

**Cumulative volunteer history:** `runner_id` only exists in `2026HLdata.csv`,
so there's no ID-based cross-year join for service points. Built one by
matching `First_Name`+`Last_Name` (ASCII-folded, lowercased) across
`2022HLdata.csv`-`2026HLdata.csv` and summing `Volunteer_Shifts`/
`Volunteer_Points`. This is the same name-matching approach this project
already used for retention before `lottery_panel.csv` existed, with the same
known weakness (nicknames, married-name changes, common names miss or rarely
mis-merge some people) -- an approximation, not an audit figure. Trailwork is
NOT summed (Garret's framing: t is one-year-only), so 2026's own
`Extra_Trailwork_Points` is used directly, same as "Original" already does.
**Known simplification:** this sums volunteer points across ALL years found
for a matched name, with no way to detect a reset (running the race) in
between for pre-2026 applicants -- an upper bound on "cumulative since last
reset" for anyone who reset mid-window, though that's the minority case in
any given year.

**Setup:** real 2026 pool (`Status %in% c("drawn","waitlist","lost")`, same
filter `generate_synthetic_years.R` uses), raw finish counts via the same
panel-based reconstruction `app.R` uses for the 0.5-weighted-finish bucket,
both formulas at today's live dashboard defaults, odds via `calc_odds()`
(mean-field recursion) at 2026's actual lottery-only picks (96 M / 114 F).
Sanity check passed: `sum(odds)` == `n_picks` for both formulas, both pools.
Outputs: `sim_results/odds_shift_comparison.csv` (per-applicant),
`sim_results/odds_shift_by_profile.csv` (bucketed by pool x previous-apps x
raw-finishes), `sim_results/odds_shift_scatter.png` (every applicant's odds,
Original vs Boosted, by pool).

**Findings:**
- Both formulas sum to the same picks by construction -- this redistributes
  odds within a pool, it doesn't change the pool's total. The scatter is
  mostly near the diagonal; most individual shifts are a few points either
  way, with a longer tail among men (more n/finish/service combinations).
- **Biggest structural driver: Original's service term is additive, Boosted's
  is multiplicative.** `mult*log(s+1)` is added on top of `exp^(n+k+1)`
  regardless of n, so for a low-n applicant (small base ticket count) any
  service credit is a huge *relative* boost; for a high-n veteran the same
  raw service credit barely moves the needle. Boosted's `v+t` scales
  `b^n` itself, so a given v/t level is close to the same *percentage* boost
  at any n. Net effect: low-n applicants with real trailwork/volunteer
  totals (e.g. a first-time female applicant with 5 trailwork shifts, 0
  volunteer) lose under Boosted (odds -21pp in one case) because Boosted's
  t_cap (0.5, i.e. +50% at most) is a much smaller prize than what the
  uncapped log term was handing them; meanwhile veterans with real
  cumulative volunteering (e.g. a 3-prior-apps man with 30 cumulative
  volunteer shifts) gain substantially (+26-30pp in several cases) because
  that credit now compounds with `b^n` instead of being squashed by `log`.
- **3+-time finishers lose the most of any group** (-26pp for two men with 2
  prior apps and 3 lifetime finishes): this is Boosted's bonus-per-finish
  table working exactly as designed (1 finish = +100%, 2 = +50%, 3+ = only
  +10%, deliberately NOT a ramp-up) -- Original's ramp instead gives 3-finish
  veterans its maximum k (the formula's cap, hit exactly at ramp length 3).
  Consistent with Caleb's original ask to "temper the previous-finish boost,"
  though Boosted goes further than Original's floor-based tempering: a
  single-time finisher is now worth noticeably more than a 3-time veteran,
  not just capped at the same ceiling.
- Bucketed summary (`odds_shift_by_profile.csv`) shows this pattern
  consistently across pool x n x finishes cells: the shift is close to 0 for
  the bulk of each pool at low cumulative-v (the majority with cum_v near 0),
  and grows in magnitude with cumulative v, trailwork, or raw finish count --
  exactly the three terms that behave differently between the two formulas.

No change to Garret's earlier decision pending here -- this is purely the
requested summary, not a recommendation to adopt Boosted over Original.

## 2026-11-02 (3) — Exponent/Base default unified at 2 for both formulas

Small follow-up to entry (2) below: "Boosted" used to nudge the shared
"Exponent / Base" slider to 3 the moment it was selected (Garret's original
proposed default for the old decoupled design). Garret asked for both
formula styles to default to base 2 instead -- removed that nudge in
`app.R`'s `observeEvent(input$formula_family, ...)`. The slider's own
baseline value was already 2, so "Original" was unaffected; "Boosted" now
also opens at b=2 until moved by hand. The separate "Ramp length" nudge to
2 for "Boosted" (unrelated to the base) is untouched.

## 2026-11-02 (2) — Auto-waitlist simulation + simulated 2027-2030 years

**Sidebar follow-up (resolves most of the earlier entry's "still open" list):**
Garret's answers: Max Boost stays untouched for "Original"; "Boosted"'s k no
longer shares that slider at all -- it got its own direct slider in k's own
units (0-2, default 1.5 = today's exact production ceiling: "we don't want
to do much more than double"). v/t scale+cap sliders confirmed fine as
built. Exponent/Base floor stays at 2 (not going lower).

**Auto-waitlist rule, actually simulated (not just reasoned about) --
`cohort_sim.R`'s `simulate_lottery()` gained `waitlist_tiers` /
`primary_picks` / `waitlist_throughput` params (backward compatible: default
`waitlist_tiers = 0` reproduces every existing scenario exactly). Mechanic:
every year, recompute whichever n value(s) are currently highest in the pool
(`waitlist_tiers` of them -- a RELATIVE threshold, not fixed), and give
non-drawn members of that tier first priority for that year's waitlist
call-ups (random tiebreak), ahead of the ordinary ticket-weighted waitlist
order. Confirmed against Garret's own numbers first: `2026HLdata.csv` has
exactly 28 men at 3 prior apps and 5 at 4 (today's max), matching his "28
with 3... 5 with 4" example exactly.

Hit a real bug while building this: `sample(x)` on a length-1 numeric `x`
means "shuffle `1:x`," not "here is your one element" (the same gotcha
`app.R`'s `simulate_draw()` already has a comment about) -- with exactly one
tier member, this silently turned one real row index (e.g. row 2203) into a
fabricated "tier" of up to 2203 fake members. Fixed by guarding the `sample()`
call when the tier has 0-1 members. Worth remembering: this exact gotcha has
now bitten this codebase twice.

**Result** (`auto_waitlist_sim.R`, `Rscript cohort_sim.R`'s own formula,
growth 25%/yr, 18 simulated years, 15 reps -- see
`sim_results/auto_waitlist_backlog.{csv,png}`): the answer depends sharply
on how many tiers get priority, and it's more nuanced than "yes, forever":

- **Single tier (just this year's single highest n, matching Garret's own
  example literally)**: tier size oscillates 4-30 people/year (grows while a
  cohort ages, resets when it breaks into a thinner, older n-bracket) and
  mostly clears within the ~22 (M) / ~28 (F) annual waitlist throughput.
  Cumulative never-served count does slowly drift upward over 18 years (0 to
  62 men, 0 to 85 women) -- a real, slow backlog, but NOT runaway: most years
  fully clear, and it looks much closer to "a bit more friction" than "lasts
  forever."
- **Two tiers (Garret's own proposed extension -- "we could also add a
  second year")**: a different story. Tier size is routinely 40-110+
  people/year, far exceeding the fixed waitlist throughput almost every
  year, and the backlog compounds essentially monotonically -- 667 men and
  802 women NEVER served after 18 years, with no sign of leveling off. This
  is the "lasts essentially forever" dynamic Garret's intuition flagged,
  but it only shows up once a SECOND tier is added; the single-tier version
  he described concretely is much closer to self-clearing.
- Takeaway: if this rule gets adopted, one tier (not two) is the version
  that doesn't quietly turn into a permanent, growing waitlist.

Caveat: `cum_unserved` is a worst-case running sum (assumes nobody in the
backlog ever drops out and re-qualifies every subsequent year); real
attrition at high n (retention is only ~50-57% even without this rule) means
the true number is somewhat lower. Didn't model attrition OUT of backlog
status specifically -- a natural next step if this gets implemented for
real, not just explored here.

**Simulated 2027-2030 applicant pools** (`generate_synthetic_years.R`, new
"(simulated)" options in `app.R`'s Data Year dropdown): advances the real
2026 pool forward one seeded run under the production formula (bootstrapped
rookies from real profiles, panel-based retention/dormancy, 25%/yr growth),
keeping Volunteer_Points and Extra_Trailwork_Points SEPARATE throughout
(unlike `cohort_sim.R`, which only ever needs their sum and collapses them
on load -- app.R's "Boosted" family needs them apart, so this is a
standalone script, not a `cohort_sim.R` modification). Men's simulated pool
grows 935 (2026) -> 1303 -> 1791 -> 2364 -> 3100 by 2030 (~31-37%/yr
compounding, a bit above the 25% rookie-only input rate since the backlog
itself is also growing -- consistent with the real system's observed
25-30%/yr). These are ONE plausible scenario each, not a forecast or an
average -- re-run the script for a different draw.

---

## 2026-11-02 — Formula consolidation: "boosts" design replaces decoupled/pure-power/Caleb

Garret asked to simplify the dashboard's selectable formula families from
four down to two, and to redesign the second family around an explicitly
interpretable shape: `Tickets = b^n * (1 + k + v + t)`, where k (finish
bonus), v (volunteer), and t (trailwork) are each independently capped
somewhere in the 0-to-3-or-4 range, so every term reads directly as a
percentage boost on top of the waiting-time term (e.g. k=1.5 means "+150%
tickets from finishes alone").

**What changed:**
- Removed "Pure power, no service credit" and "Caleb's proposal" from the
  sidebar's `Ticket formula` selector. Only "Original" (the system's
  actual 2026 formula, `exp^(n+k+1) + mult*log(s+1)`) and the new
  "Boosted" family remain selectable.
- "Boosted" replaces the old "Garret's decoupled proposal"
  (`b^n * 2^(k+v+t)`, with k/v/t as exponents and v deliberately left
  uncapped, "sky high"). The new shape drops the exponential wrapper
  entirely: k, v, and t are now linear terms added to 1, each capped —
  v is no longer uncapped. This is a real behavior change for anyone who
  had explored the old decoupled family with a large volunteer total; the
  new design trades "sky high" for "every term bounded and
  interpretable," which was the explicit point of the request.
- `garret_k_cap()` (app.R) now converts the "Max Boost" slider's multiplier
  unit into a LINEAR cap for "Boosted" (`k_cap = max_boost - 1`) instead of
  a log-base cap — there's no exponent left for k to be capped against.
  "Original" keeps the old log-based conversion unchanged.
- Added a new "Volunteer cap" slider (`v_cap`), mirroring the existing
  "Trailwork cap," and widened both caps' slider range from 0-2 to 0-4 to
  match the "0 to 3 or 4" design target. Default behavior for "Original"
  is unaffected throughout.
- `build_ticket_formula()`'s `caleb` case is deleted outright (nothing else
  referenced it). The `pure_power` case is KEPT in `lottery_projection.R`,
  but no longer reachable from the sidebar selector — `app.R`'s
  `convergence_projection()` still calls it directly by name for its
  fixed, already-documented base-3/base-4 historical comparison chart
  (unrelated to the interactive selector). Flagged to Garret as a judgment
  call rather than silently removed; open to deleting that chart too if
  he'd rather.

**Still open / asked Garret directly (see chat, not reproduced here):**
whether the `v_cap`/`t_cap` default values (2 and 0.5) and the "Boosted"
family's nudge-on-select defaults (b=3, ramp=2, Max Boost=4) are the
magnitudes he actually wants, and a batch of sidebar-control questions
(Service-Credit Multiplier's continued relevance, whether Exponent/Base's
2-5 range still makes sense now that "Boosted" wants friendlier small-b
values, whether the Finish-Bonus Ramp section's simplification now that
Caleb's exception is gone changes anything else) raised for his review
before changing further defaults.

**Also discussed, not yet implemented:** an "auto-waitlist" rule where
anyone in the most-oversubscribed applicant class who loses the lottery
goes automatically to the top of next year's waitlist (ranked by total
points, random tiebreak) instead of back into the ordinary pool. Not
coded yet — see chat for the back-of-envelope reasoning on why this
tier, once anyone enters it, likely never fully clears (more losers from
that class enter every year than the class's own waitlist callups remove).

## 2026-10-13 (12) — Merging dashboardguy's branch into main

**Rollback point:** before this merge, `main` is tagged
`pre-dashboard-merge-2026-10-13` (pointing at commit 9a2cbf6, the last
commit before any of dashboardguy's `app.R` work lands on `main`). To
revert the dashboard to the pre-redesign version:

    git checkout pre-dashboard-merge-2026-10-13 -- app.R lottery_projection.R

or, to roll `main` all the way back:

    git reset --hard pre-dashboard-merge-2026-10-13

That tag is the single rollback anchor for everything described below.

**What's being merged**, from branch `worktree-agent-a58abef50e243d5a8`
(14 commits, dashboardguy -- a forked background agent, not written by
Garret, though reviewed and steered by him and Claude round by round all
day): the 2026-data/Monte-Carlo crash fixes, the odds-dot-plot
guaranteed-entry contamination fix, the generalized RAMP/FLOOR/MAX-BOOST
knob for the finish-bonus term `k` (applying to every formula family
except `caleb`, where `k` is additive rather than exponential), the new
"Garret's decoupled proposal" formula family (`b^n * 2^(k+v+t)`, with its
own v_scale/t_scale/t_cap sliders), the dynamic ticket-formula display
string, the collapsible Finish-Bonus-Ramp help text, the default-year
correction (2026), and the repositioned Guaranteed-Entry Snapshot box
(now a standalone element between the odds results and the Multi-Year
Projection section, visible only once a guarantee rule is selected). Full
round-by-round detail for all of this is in the entries below this one
(dashboardguy's own log entries, carried over verbatim by the merge).

Still true after the merge: nothing has been pushed to GitHub, nothing
has been deployed to shinyapps.io. The live site at
garretchristensen.shinyapps.io/LotteryDesign/ is unaffected until Garret
deploys explicitly.

---

## 2026-10-13 (11) — Dashboard (app.R): generalized Max Boost slider to every formula family (not just Garret's decoupled proposal)

**Status: local changes only, in a git worktree (`worktree-agent-a58abef50e243d5a8`), NOT committed to main/pushed/deployed.**

Garret's feedback on round (6)/(7)'s Max Boost slider: "the Finish Bonus
Ramp is in the right place but the third one (Max finish-bonus boost
(multiplier):) only appears when you've selected Garret's version of the
equation. In fact, K is in pretty much all equations, so the slider
should appear (and work) regardless." He's right: `k` feeds into every
`build_ticket_formula()` arm (`lottery_projection.R`) except it enters
each one differently, and only `garret_decoupled`'s arm was ever wired to
the adjustable cap -- every other family was stuck on the hardcoded
`k_cap <- 0.5 * ramp` baked into `derive_k_from_finishes()`.

### What was actually checked before touching anything (per the task's
explicit instruction to re-read the code, not assume)

Re-read `derive_k_from_finishes()`, `garret_k_cap()`, and every
`build_ticket_formula()` arm before changing anything. Two things worth
recording because they contradict a plausible-sounding assumption:

1. **There is no separate selectable "base 3" / "base 4" formula
   family.** `pure_power` is ONE family, `exp_val ^ (n + k)`, using the
   SAME shared "Exponent / Base" slider (`input$exp`, default 2) that
   `current` also uses. The selectInput choice label's "(e.g. 3^(n+k) or
   4^(n+k))" is just illustrating what moving that slider does, not two
   separate hardcoded-base families. So there is no meaningful
   distinction between a "base3 default" and a "base4 default" in the
   actual code -- both are the same family at different live slider
   positions.
2. **`garret_decoupled`'s k-term base is NOT the shared `exp` slider.**
   Its formula is `exp_val ^ n * 2 ^ (k + s)` -- by the explicit
   "decoupling" design from the 2026-10-13 "Decoupled formula design"
   entry, the `2^(...)` factor bounding the veteran bonus is a SEPARATE,
   always-fixed base 2, independent of whatever `exp_val`/`b` is set to.
   So this family's cap conversion was already (and remains) `log2(...)`
   regardless of the Exponent/Base slider -- it does NOT use "the
   adjustable exp/b input," contrary to what a naive reading of the base
   math might suggest.

Given (1) and (2), the correct generalization is base-dependent per
family's actual formula shape, not a single formula applied uniformly.

### The fix

**`garret_k_cap(family, max_boost, exp_val = 2)`** (top of `app.R`) now
computes a cap for every family except `caleb`:
```r
garret_k_cap <- function(family, max_boost, exp_val = 2) {
  if (identical(family, "caleb")) return(NULL)
  base_for_cap <- if (identical(family, "garret_decoupled")) 2 else as.numeric(exp_val)
  log(as.numeric(max_boost), base = base_for_cap)
}
```
- `current` / `pure_power`: `k` shares the exponent with `n`
  (`exp_val^(n+k+1)` / `exp_val^(n+k)`), so `base_for_cap = exp_val` --
  the live "Exponent / Base" slider, default 2.
- `garret_decoupled`: unchanged, `base_for_cap = 2` always (decoupled by
  design, per above).
- `caleb`: returns `NULL`, same as `derive_k_from_finishes()`'s own
  "nothing passed -> use `0.5*ramp`" default -- i.e. **caleb's k keeps
  exactly today's hardcoded cap, completely unaffected by the Max Boost
  slider.** Decision, per the task's explicit fallback option: caleb's
  `k` is additive (`exp_val^n + n*(k+s)`), not an exponent, so there is no
  base `b` for which "a boost multiplier" has a coherent meaning --
  capping it via `log_b(max_boost)` would be mathematically arbitrary.
  Rather than inventing one, the slider is shown (per the task's explicit
  "should appear regardless" instruction) but documented, right next to
  it via a `caleb`-only `conditionalPanel` helpText, as having no effect
  for this family. Lower priority anyway, since `caleb` is already
  documented elsewhere as "nearly a no-op vs. base4."
- All 5 call sites (`output$ticketFormula`, `output$kRampPlot`,
  `base_data()`'s two branches, `output$userTickets`) now pass
  `input$exp` through to `garret_k_cap()`.

**UI:** the `sliderInput("max_boost", ...)` was un-wrapped from its old
`garret_decoupled`-only `conditionalPanel` and moved to sit unconditionally
right after `k_floor` (where round (7) had already relocated it), so it's
always visible for every family, same position as before. Range widened
from 1.1-5 to 1.01-20 since `current`/`pure_power` can now drive this
against a base up to 5 (the Exponent/Base slider's max), not just
`garret_decoupled`'s ~2x-ish range. A new always-visible `helpText()`
explains which base the cap applies against per family, and a
`caleb`-only `conditionalPanel` helpText explains the no-effect decision
above.

**Default value, and why it had to be exactly `2^1.5`:** the slider's
default is `2^1.5` (~2.828x), not `2.0`. Derivation: at this app's
production defaults (`exp = 2`, `k_ramp = 3`), the OLD hardcoded cap was
`k_cap <- 0.5 * ramp = 1.5`. For the new generalized cap to reproduce that
*exactly*, `log_2(default_max_boost)` must equal `1.5`, i.e.
`default_max_boost = 2^1.5`. Checked in R that this round-trips to bit-for-
bit `1.5` (`log(2^1.5, base = 2) == 1.5` is `TRUE`, not just
approximately), so there is no floating-point slack between the slider's
stored value and the cap it produces. Verified the rendered UI actually
carries this: `as.character(ui)`'s `max_boost` slider shows
`data-from="2.82842712474619"` to full double precision, not a step-
rounded `2.8`.

Since `current` and `pure_power` both raise `k` against the exact SAME
live base (`exp_val`, shared, default 2), this single default (`2^1.5`)
correctly reproduces the old hardcoded behavior for BOTH families
simultaneously -- there was never a need for a separate "base3 default"
vs. "base4 default," because (per the finding above) those aren't actually
separate families, and the pre-change hardcoded cap (`0.5*ramp`) was never
family-specific to begin with. `garret_decoupled` keeps its own default of
`2.0` (base always 2, paired with its own `k_ramp` default of 2 -> `k_cap
= log2(2) = 1`, the original "2x veteran cap"), unchanged from round (6).

**`observeEvent(input$formula_family, ...)`** (the same one already
nudging `exp`/`k_ramp` for `garret_decoupled`) gained a second branch:
switching into `current` or `pure_power` now nudges `max_boost` to
`input$exp ^ (0.5 * input$k_ramp)`, using WHATEVER `exp`/`k_ramp` are
currently set to at that moment -- not hardcoded 2/3 -- so that re-
selecting either family re-centers Max Boost on "today's old rule" given
the live base/ramp, even after bouncing in from `garret_decoupled` (which
leaves `exp`/`k_ramp` at 3/2). On a fresh app load (family starts as
`current`, `ignoreInit = TRUE` so the observer never fires), the slider's
own built-in default (`2^1.5`) already matches what this branch would
compute anyway (`2^(0.5*3)`), so there's no discontinuity between the
static default and the nudge logic. `caleb` is deliberately NOT nudged
(no effect to nudge toward).

### Critical acceptance test: `current` at its new default still reproduces `Weighted_Finishes` exactly

Re-ran the exact regression `a4e6692` established (default ramp=3,
floor=0.5 must reproduce 2026's `Weighted_Finishes` column with ZERO
absolute error), now through the new generalized `garret_k_cap()` path
instead of the old hardcoded branch, via `shiny::testServer()` against the
real server function with `formula_family = "current"`, `exp = 2`,
`k_ramp = 3`, `k_floor = 0.5`, `max_boost = 2^1.5` (the slider's actual new
default):

```
n rows: 1256
max_boost input value: 2.828427
exp input value: 2
max abs diff k vs Weighted_Finishes: 0
ALL EXACT: TRUE
```

**PASSED.** `max(abs(df$k - as.numeric(df$Weighted_Finishes))) == 0`
exactly, same zero-error bar `a4e6692` set. This was run and confirmed
BEFORE anything else was considered done, per the task's explicit
ordering requirement.

### Further verification

- **Slider's effect is real, not cosmetic**, via `shiny::testServer()`
  comparing `output$userTickets` at default vs. a moved Max Boost, same
  example applicant (`apps=2, finishes=2, volunteer=0, trailwork=0`)
  throughout:
  - `current` (exp=2, k_ramp=3): default (2.828) -> 16 tickets; moved to
    4.0 -> 20.16 tickets. Changed, as expected (`k` rises from 1 to
    1.333).
  - `pure_power` at exp=4 (i.e. "base 4"): default (`4^1.5=8`) -> 64
    tickets; moved to 16.0 -> 101.59 tickets. Changed.
  - `caleb` at exp=3: default (2.828) -> 11 tickets; moved to 100 -> 11
    tickets. **Identical**, confirming the documented no-effect decision
    holds in practice, not just in the helper function.
  - `garret_decoupled` (exp=3, k_ramp=2): mb=2.0 -> 18 tickets; mb=4.0 ->
    36 tickets (exactly 2x, as expected -- unchanged from round (6)'s own
    verification).
- **No NAs/errors across all families x a range of Max Boost values**:
  `shiny::testServer()` swept all 4 formula families x 6 `max_boost`
  values (1.05, 2.0, `2^1.5`, 5, 10, 19.9) x all 4 data years
  (2023-2026) = 96 combinations, checking `base_data()` (no NA/non-finite
  tickets), `assigned_data()` (renders, nonzero rows), `output$userTickets`
  (finite), and `output$ticketFormula` (renders) at each. **0 errors out
  of 96.** (First pass of this sweep surfaced an unrelated gap in the test
  harness itself -- two inputs, `no_firsttime_zero`/`auto_zero_finishes_only`
  /`years_to_project`, that `assigned_data()`/the projection reactives read
  but my test script hadn't set -- not a bug in `app.R`; fixed the test and
  reran.)
- **UI checks against the real rendered page**: launched the real app with
  `shiny::runApp()` on a local port and curled the served HTML -- `HTTP
  200`; exactly one `id="max_boost"` slider in the page (not duplicated),
  with no `conditionalPanel`/`display:none` wrapper around it any more
  (sits as a direct sibling right after `k_floor`'s slider, same as
  round (7)'s layout, just no longer gated); `data-from="2.82842712474619"`
  confirms the exact default survives real rendering, not just
  `as.character(ui)`'s pre-render. Killed the process after curling;
  nothing left running.
- `git diff --stat`: only `app.R` touched, +169/-49 lines (mostly doc
  comments explaining the base-per-family reasoning above).

### Left for Garret

- The Max Boost slider's range (1.01-20) is wide enough to cover every
  family at the Exponent/Base slider's own max (5) at the default Ramp
  length (3) with headroom, but an extreme combination of base=5 AND a
  widened Ramp length (e.g. 6) could in principle want a cap above 20
  (`5^3=125`) -- not reachable via the automatic nudge (which only fires
  going into `current`/`pure_power`, using whatever base/ramp are current
  at that moment) unless you'd already cranked both sliders to their maxes
  first. Judged not worth a much-wider range for a corner this far from
  anything realistic; flagging in case Garret wants to stress-test it.
- Caleb's "no effect" decision is a judgment call per the task's own
  fallback option, not something Caleb specified -- easy to revisit if
  Garret/Caleb want a different (necessarily somewhat arbitrary) mapping
  for an additive k term.

### Files touched

Only `app.R`. Not merged to main, not pushed, not deployed to
shinyapps.io.

---

## 2026-10-13 (10) — Dashboard (app.R): corrected Guaranteed-Entry Snapshot placement (un-nested from Multi-Year Projection)

**Status: local changes only, in a git worktree (`worktree-agent-a58abef50e243d5a8`), NOT committed to main/pushed/deployed.**

Garret's feedback on round (9) below: "Why would '(this year's data, no
projection needed)' be instilled in the 'Multi-year projection' space?" He
was right, and round (9)'s placement was a mistake, not what he asked for.
Round (9) moved the `wellPanel(h4("Guaranteed-Entry Snapshot (this year's
data, no projection needed)"), textOutput("autoSnapshot"))` -- wrapped in
`conditionalPanel(condition = "input.auto_at != 'none'", ...)` -- from the
top of `mainPanel()` to *inside* the collapsible "Multi-Year Projection"
`tags$div(id = "projectionPanel", ...)` block, reasoning that both sections
were "about the same guaranteed-entry rule." That reasoning doesn't survive
contact with the box's own label: a box that explicitly advertises "no
projection needed" has no business living inside the one section whose
entire purpose is projection. Self-contradictory UI, exactly as Garret said.

**Fix:** moved the same `conditionalPanel(...)`-wrapped `wellPanel(...)`
(content and conditional wrapper both unchanged from round (9) -- only the
wrapper was the right call, not the location) out of `projectionPanel`
entirely. It's now a standalone sibling element in `mainPanel()`'s own
flow, placed in the gap between the odds-results content above (Lottery
Odds Summary / Detailed Odds / Distribution of Odds / the two "Picks by..."
histogram sections) and the "Show/Hide Multi-Year Projection" button +
`projectionPanel` div below -- not nested inside any projection-specific
wrapper, div, or collapsible panel. This also fixes the side effect round
(9) flagged but didn't resolve: since the snapshot box is no longer inside
`projectionPanel`, it no longer depends on that section's collapsible state
at all -- it renders as soon as a guaranteed-entry rule is selected,
regardless of whether "Multi-Year Projection" is expanded or collapsed.

**Verification:**
- Rendered the real `ui` object (`as.character(ui)`), confirmed by string
  position that "Guaranteed-Entry Snapshot" (offset 21279) falls after
  "Distribution of Odds" (offset 19213) and before both the "Show/Hide
  Multi-Year Projection" button (offset 21561) and the "Multi-Year
  Projection (Men's pool)" collapsible-title div (offset 21674) -- i.e.
  strictly in the gap between the odds-results content and the projection
  content, in document order.
- Parsed the rendered HTML with `xml2::read_html()` and confirmed
  structurally (not just by string offset) that the `h4` containing
  "Guaranteed-Entry Snapshot" is **not** a descendant of
  `//div[@id="projectionPanel"]` (`xml_find_all(proj_node, ".//*[contains
  (text(), 'Guaranteed-Entry Snapshot')]")` returns zero matches) -- it is
  a true sibling, not nested inside the projection panel's subtree. Also
  confirmed the `conditionalPanel` wrapper survived the move intact:
  its ancestor div still carries `data-display-if="input.auto_at !=
  'none'"`.
- `shiny::testServer()`: set a full explicit input list (formula_family =
  "current", year_select = "2026", default Nm/Nw, deterministic odds
  method, etc.) and checked `output$autoSnapshot` both with `auto_at =
  "none"` (renders "No automatic-entry guarantee is active.") and
  `auto_at = "3"` (renders "Guaranteed entry at 3+ prior losses, using 2026
  data: 61 men already qualify (vs. 95 men's slots total), 11 women already
  qualify (vs. 103 women's slots total)."). Both render without error; only
  unrelated ggplot cosmetic warnings ("Removed N rows ... geom_point()")
  from other reactive outputs appeared, same as round (9) saw, not errors.
- `git diff` confirms the only change is removing the `wellPanel`/
  `conditionalPanel` block from inside `projectionPanel` and re-inserting
  the identical block (same conditional, same wellPanel contents) a few
  lines earlier, as a sibling `br()`-separated element -- no other app.R
  content touched.

---

## 2026-10-13 (9) — Dashboard (app.R): moved Guaranteed-Entry Snapshot out of the top of the results

**Status: local changes only, in a git worktree (`worktree-agent-a58abef50e243d5a8`), NOT committed to main/pushed/deployed.**

Garret's feedback: it's bad UI to have the "Guaranteed-Entry Snapshot"
`wellPanel()` as the very first thing in `mainPanel(...)`, above even
"Lottery Odds Summary" -- every visit to the app led with a usually-inactive
box ("No automatic-entry guarantee is active.") before showing any of the
core odds results.

**Fix:** removed the `wellPanel(h4("Guaranteed-Entry Snapshot..."),
textOutput("autoSnapshot"))` from the top of `mainPanel()` and moved it
into the existing `projectionPanel` block, immediately before `h5("Does
the current guaranteed-entry rule become oversubscribed?")`. That section
is about the exact same guaranteed-entry rule (just the forward-looking,
multi-year version), so the current-year snapshot of the rule's state now
sits right next to its own longer-run analysis instead of hogging the top
of the page. `mainPanel()` now leads with "Lottery Odds Summary" as its
first content, as requested.

**Also did (the optional part of the task):** wrapped the moved
`wellPanel()` in `conditionalPanel(condition = "input.auto_at != 'none'",
...)`. Reasoning: `autoSnapshot` always renders *something* -- when no
guarantee rule is selected (the default, `auto_at == "none"`) it just
prints "No automatic-entry guarantee is active." Now that the box lives
next to the oversubscription analysis rather than at the top of the page,
that empty-state message would just be dead space sitting above "Does the
current guaranteed-entry rule become oversubscribed?" every time someone
is *not* evaluating a guarantee rule -- which, per the UI's own `auto_at`
default, is most of the time. Hiding it entirely until a rule is actually
selected (`"2"`/`"3"`/`"4"`, i.e. guaranteed by 3rd/4th/5th try) means the
box only ever appears when it has something concrete to report, consistent
with how the "does it become oversubscribed" table/plot below it already
behave (`output$autoTierTable` and `output$autoTierPlot` already return
`NULL` when `auto_at == "none"` -- see the existing `if (input$auto_at ==
"none") return(NULL)` guards in the server code around line 1259 (now
shifted a few lines by this diff) -- so this just extends the same
"nothing to show when no rule is active" convention to the snapshot box
instead of leaving it as the one exception that always renders).

One side effect worth flagging: the snapshot box is now inside the
collapsible "Multi-Year Projection" `projectionPanel` div (toggled by the
"Show/Hide Multi-Year Projection" button), so it's collapsed/hidden by
default along with the rest of that section rather than always-visible on
page load. This was a deliberate tradeoff, not an oversight -- the
alternative (pulling it out of the collapsible div so it's always visible
but still lower on the page) would have left it floating awkwardly between
"Picks by Weighted Finishes" and the collapsible projection button, further
from the oversubscription content it's actually paired with. If Garret
wants it visible without expanding "Multi-Year Projection," the fix is to
move the `conditionalPanel(...)` block just above the
`actionButton("toggleProjection", ...)` line instead of inside
`projectionPanel`'s `tags$div` -- flagging here rather than guessing which
he'd prefer.

**Verification:**
- Rendered the real `ui` object (`as.character(ui)`) and checked string
  positions: "Guaranteed-Entry Snapshot" now appears *after* "Lottery Odds
  Summary" in the HTML (previously before), and only 184 characters before
  "Does the current guaranteed-entry rule become oversubscribed?" -- i.e.
  immediately adjacent, inside the same `projectionPanel` div. Confirmed
  the `conditionalPanel` renders as `data-display-if="input.auto_at !=
  'none'"` wrapping the `well` div in the output HTML.
- `shiny::testServer()`: set a full explicit input list (`current` family,
  2026 data, deterministic odds, etc.) and checked `output$autoSnapshot`
  both with `auto_at = "none"` (renders "No automatic-entry guarantee is
  active.") and `auto_at = "3"` (renders "Guaranteed entry at 3+ prior
  losses, using 2026 data: 61 men already qualify (vs. 96 men's slots
  total), 11 women already qualify (vs. 114 women's slots total)."). Both
  render without error; only unrelated ggplot cosmetic warnings
  ("Removed N rows ... geom_point()") from other reactive outputs appeared,
  not errors.
- `git diff` confirms the only change is the `wellPanel` relocation plus
  its new `conditionalPanel` wrapper and an explanatory comment -- no
  server-side logic touched.

## 2026-10-13 (8) — Dashboard (app.R): un-tabbed the sidebar (partial revert of `51e29e8`)

**Status: local changes only, in a git worktree (`worktree-agent-a58abef50e243d5a8`), NOT committed to main/pushed/deployed.**

Garret asked for one specific piece of `51e29e8` (round (6) below) undone:
the `tabsetPanel("Ticket Formula Designer" / "Observed Applicant Stats")`
that split the sidebar into two tabs. He wants "Observed Applicant Stats"
back to a plain stacked block below the formula-designer controls, as it
was before that commit -- just not as tabs. The other two things
`51e29e8` did (the `ticketFormula` string-leak fix, and adding the
adjustable Max Boost slider) are unaffected and explicitly kept, including
`cc14a13`'s later move of that slider down next to `k_ramp`/`k_floor`.

**Fix:** removed the `tabsetPanel(type = "tabs", ...)` wrapper and its two
`tabPanel(...)` calls, along with the comment block explaining the tab
split (now stale) and the `br()` that was added right after the first
`tabPanel(` open. The "Observed Applicant Stats" block (`statsTitle`,
`avgAppsStats`, `avgFinishesStats`, `trailworkStats`, `volunteerStats`)
moved back to its original position -- directly after the `hr()` following
`verbatimTextOutput("userTickets")` and before `h4("Multi-Year Projection
(Men)")`, with an `hr()` on both sides, matching the pre-`51e29e8` layout
exactly (confirmed against `git show 51e29e8^:app.R`). Nothing else in the
sidebar, and nothing server-side, changed.

**Verification:**
- Rendered the real `ui` object (`as.character(ui)`): no `tabbable`,
  `tab-pane`, or `nav-tabs` CSS classes anywhere in the HTML (the tabset is
  gone); every control/output id that was there before (`formula_family`
  through `runProjection`, including `max_boost`, `k_ramp`, `k_floor`,
  `statsTitle`, and the four stats `textOutput`s) is still present; and the
  DOM order confirms `userTickets` precedes `statsTitle` precedes
  "Multi-Year Projection" text, i.e. stats sit between the example-applicant
  preview and the projection controls, as before.
- Re-checked `k_ramp` < `k_floor` < `max_boost` adjacency (593 characters
  apart) in the rendered HTML -- `cc14a13`'s slider relocation is untouched
  by this revert.
- `shiny::testServer()` across all 4 formula families (`current`,
  `pure_power`, `caleb`, `garret_decoupled`) with a full set of explicit
  inputs: `base_data()` and `assigned_data()` both return 1256 rows for
  every family, `output$userTickets` renders non-empty text, and
  `output$ticketFormula` has no leaked `[` bracket for any family except
  `pure_power`'s legitimate, unchanged `[service points have no effect in
  this family]` caveat -- confirming the string-leak fix from `51e29e8`
  is still intact and this revert touched none of that logic.
- `git diff` against the pre-revert tree shows exactly the tabsetPanel/
  tabPanel removal and the stats block moving back in place -- no other
  lines changed.

## 2026-10-13 (7) — Dashboard (app.R): moved Max Boost slider next to Ramp/Floor

**Status: local changes only, in a git worktree (`worktree-agent-a58abef50e243d5a8`), NOT committed to main/pushed/deployed.**

Pure layout fix, no logic change. Garret reported that the "Max
finish-bonus boost (multiplier)" slider (`max_boost`, added in round (6)
below) was sitting away from the other two sliders that drive the same
k(finishes) mechanic -- `k_ramp` ("Ramp length") and `k_floor` ("Floor"),
from the "Finish-Bonus Ramp (k)" section (`a4e6692`). `max_boost` lived up
in the `garret_decoupled`-only `conditionalPanel` right after the formula
family selector (alongside `v_scale`/`t_scale`/`t_cap`), several hundred
lines of UI away from `k_ramp`/`k_floor` further down the sidebar.

**Fix:** removed the `max_boost` `sliderInput` from that upper
`conditionalPanel` (which still has `v_scale`/`t_scale`/`t_cap`, unchanged)
and added it immediately after `k_floor`'s `sliderInput`, in its own small
`conditionalPanel` (same `condition = "input.formula_family ==
'garret_decoupled'"` as before, so it's still only shown for that family)
-- right before `plotOutput("kRampPlot", ...)`. Order top-to-bottom is now
Ramp, Floor, Max Boost, as requested. No change to any server-side logic,
`garret_k_cap()`, `derive_k_from_finishes()`, or help text content -- only
where the slider's markup sits in the sidebar.

**Verification:**
- Rendered the real `ui` object and checked `id="k_ramp"`/`id="k_floor"`/
  `id="max_boost"` positions in the HTML string: order is `k_ramp` <
  `k_floor` < `max_boost`, with only ~600 characters (the wrapping
  `conditionalPanel` div) between `k_floor` and `max_boost`, versus ~5,100
  characters previously separating `max_boost` from its old neighbor
  `v_scale`.
- Launched the real app with `shiny::runApp()` on a local port and curled
  the served page: same adjacency check against actual served HTML (not
  just pre-render) -- confirmed. Killed the process afterward; nothing left
  running.
- `shiny::testServer()` regression check across all 4 formula families
  (`current`, `pure_power`, `caleb`, `garret_decoupled`) with a full set of
  explicit inputs (year, odds method, exponent, k_ramp/k_floor,
  v_scale/t_scale/t_cap, max_boost, auto-entry toggles, odds toggles): every
  family's `output$ticketFormula`, `output$userTickets`, `base_data()`
  (1256 rows), and `assigned_data()` (1256 rows) still render/compute with
  no errors. Also checked `garret_decoupled` at `max_boost = 2.0` vs. `4.0`
  with `finishes = 2` -- both compute without error (k scales as expected
  with the cap, same as round (6)'s math, which is unchanged by this move).

## 2026-10-13 (6) — Dashboard (app.R): fixed formula-display leak, split sidebar into tabs, added adjustable Max Boost slider

**Status: local changes only, in a git worktree (`worktree-agent-a58abef50e243d5a8`), NOT committed to main/pushed/deployed.**

Garret ran this worktree's app (after round (5) below) and reported three
more issues, all now fixed in `app.R`:

### 1. Formula display leaking explanatory text (and a stray trailing character)

Garret saw the `garret_decoupled` formula box render something like
`Tickets = 3^0 * 2^(0 + 0 + 0) [b=3 controls only n-steepness; the 2^(...)
is a separate, fixed base-2 veteran/service multiplier, capped at 2x via
k] 2` -- explanatory/reasoning text and a stray character leaking into
what's supposed to be a clean math expression.

**Root cause:** `output$ticketFormula`'s `switch()` arm for
`garret_decoupled` built its display string with `paste0(...)`, and that
same `paste0()` call had a bracketed explanatory aside
(`"  [b=", exp_val, " controls only n-steepness; ...capped at 2x via
k]"`) tacked directly onto the end of the formula text -- i.e. commentary
that belongs in the UI's help text got concatenated into the live formula
string itself, a leftover from how that arm was originally drafted. (We
could not reproduce a literal trailing "2" character after the bracket
from the exact committed code via `shiny::testServer()` -- the committed
string ends in `...via k]` with nothing after it -- but whatever Garret
saw trailing there is removed along with the rest of the bracket, since
the fix deletes everything after the formula's closing parenthesis.)

**Fix:** the `garret_decoupled` arm's `paste0()` now stops at the closing
`)` of `2^(...)` -- `paste0(exp_val, "^", apps, " * 2^(", k_val, " + ",
v_contrib, " + ", t_contrib, ")")` -- nothing else appended. The
explanation of what b/k/v/t mean already lived in two places that are
NOT the formula display: the always-visible (for this family)
`conditionalPanel` helpText right above the v_scale/t_scale/t_cap sliders,
and the collapsible "Finish-Bonus Ramp" help text (added in round (4)
below). Both already existed; no new help text block was created for
this fix, only the formula string was cleaned up.

**Verification:** `shiny::testServer()` against the real server function,
`garret_decoupled` at several slider combinations (finishes=2/max_boost=2,
finishes=2/max_boost=4) -- formula text contains no `[` character and no
leaked "capped at 2x via k" substring. Also spot-checked `current` (apps=4,
finishes=2, volunteer=7, trailwork=3), `pure_power` (exp=4), and `caleb`
(exp=3, apps=3) -- all three render clean (no stray brackets); `pure_power`
intentionally keeps its own short, accurate `[service points have no
effect in this family]` note, which is a legitimate behavioral caveat, not
a reasoning-log leak, and Garret didn't flag it. Also rendered the real
`ui`/launched the real app and curled the served page -- confirmed the
string `"capped at 2x via k"` no longer appears anywhere in the rendered
HTML.

### 2. Starker visual separation: formula designer vs. observed stats, via tabs

Garret's "Observed Applicant Stats" block (the four `textOutput`s showing
real-data averages/percentages for the selected year) and the "ticket
formula designer" controls actually both live in the **sidebar** (not the
main panel -- `output$statsTitle`/`avgAppsStats`/etc. are rendered inside
`sidebarPanel()`, between the "Example Applicant Profile" section and
"Multi-Year Projection"), stacked with only an `hr()` between them. Garret
wants them on genuinely separate tabs, since one is "what ticket formula
should we use" and the other is "what does the real historical applicant
data look like."

**Fix:** wrapped the sidebar's contents in `shiny::tabsetPanel(type =
"tabs", ...)` with two tabs:
- **"Ticket Formula Designer"**: everything that drives or explores the
  formula -- Lottery Parameters (formula family selector, the live
  `ticketFormula` display, Exponent/Base, the `current`-only Service-Credit
  Multiplier, the `garret_decoupled`-only v/t/Max-Boost controls), Nm/Nw,
  the Finish-Bonus Ramp (k) section and its plot, Discrete Rules, Odds
  Calculation Method, the Example Applicant Profile sliders and
  `userTickets` preview, and the Multi-Year Projection controls (kept here,
  not in the stats tab, since it's a formula-driven exploration tool, not
  raw data).
- **"Observed Applicant Stats"**: just the four real-data `textOutput`s.

**Why `tabsetPanel` and not `bslib::navset_tab`/`navbarPage`:** this app
`library(bslib)`s only for `bs_theme()` (theming) -- it has never used any
of bslib's own navigation components, and introducing one here would be a
second "how do tabs work in this app" idiom for no benefit. Plain
`shiny::tabsetPanel()` needs no change to the outer `fluidPage()` /
`sidebarLayout()` / `sidebarPanel()` / `mainPanel()` structure (unlike
`navbarPage()`, which would require restructuring the whole page) and
renders correctly under the existing `bs_theme(bootswatch = "minty")`.
Shiny's `tabsetPanel()` hides inactive tabs with CSS only -- it does not
destroy/recreate the DOM elements inside them -- so every input keeps its
current value and every output keeps rendering regardless of which tab is
selected; this is exactly the "don't lose reactive state" requirement.

**Verification:**
- Rendered the real `ui` object: confirms a single `class="tabbable"`
  tabset, two `tab-pane` divs (one `tab-pane active`), `"Ticket Formula
  Designer"` and `"Observed Applicant Stats"` tab labels both present, and
  the `max_boost` slider's `id="max_boost"` inside the formula-designer
  tab.
- Launched the real app with `shiny::runApp()` on a local port and curled
  the served page: same checks pass against the actual served HTML, not
  just the pre-render.
- `shiny::testServer()` smoke test: switched `formula_family` through all
  4 values (`current`/`pure_power`/`caleb`/`garret_decoupled`) with the
  app now running the tabbed UI -- `output$ticketFormula`,
  `output$userTickets`, `base_data()`, and `assigned_data()` all still
  render/compute correctly for every family (no errors, no unexpected
  NAs), confirming the tab restructuring didn't silently break any
  existing reactive wiring.
- Killed the temporary local app process after curling it; nothing left
  running.

### 3. "Max Boost" slider: generalizing the hardcoded 2x veteran cap

The `a4e6692` commit's k ramp/floor mechanism, as used by
`garret_decoupled` (ramp defaulted to 2 for this family), caps k at a
fixed value of 1 once you reach `ramp` finishes -- `2^1 = 2x`, matching
Garret's explicit design goal ("2x is the ideal max benefit for being a
vet," discussed in round (3)'s entry below). Garret now wants that cap
itself adjustable, not hardcoded.

**Math:** `derive_k_from_finishes(previous_finishes, ramp, floor_val,
k_cap = NULL)` gained a `k_cap` parameter. Previously the function always
used a fixed per-finish step of 0.5 (`k(finishes) = 0.5 * min(finishes,
ramp)` up to the ramp, then `floor_val`). Now the per-finish step is
derived from the cap: `step <- k_cap / ramp`, so `k` ramps linearly from 0
up to exactly `k_cap` over `ramp` finishes, then drops to `floor_val`
exactly as before. When `k_cap` is left `NULL` (every family except
`garret_decoupled`), the function computes `k_cap <- 0.5 * ramp`
internally first -- which reproduces `step = 0.5` exactly, i.e. today's
rule byte-for-byte, for every caller that doesn't pass `k_cap` explicitly.

A new `garret_k_cap(family, max_boost)` helper (top of `app.R`, right
below `derive_k_from_finishes()`) is the one place that converts the
slider's intuitive multiplier unit into the exponent unit the ramp
function needs: `k_cap <- log2(max_boost)`, returning `NULL` for every
family except `garret_decoupled` (so those families are completely
unaffected, same as the `k_cap = NULL` default above). Every call site
that computes k for this family now passes `k_cap =
garret_k_cap(input$formula_family, input$max_boost)`:
`output$ticketFormula`, `output$kRampPlot`'s "Your settings" line,
`base_data()` (both the 2026 `Weighted_Finishes` branch and the
2023-2025 raw-`Previous_Finishes` branch), and `output$userTickets`. The
fixed "Current production rule (ramp 3, floor 0.5)" reference line in
`kRampPlot` is untouched (always `k_cap = NULL`, i.e. today's rule,
regardless of any slider).

**UI:** added `sliderInput("max_boost", "Max finish-bonus boost
(multiplier):", min = 1.1, max = 5, value = 2.0, step = 0.1)` inside the
existing `garret_decoupled`-only `conditionalPanel`, alongside
`v_scale`/`t_scale`/`t_cap` (same conditional pattern, same panel -- not a
new panel). Labeled in the multiplier unit ("2x", "4x") per the task's
explicit instruction, since that's the intuitive unit Garret thinks in,
not the underlying `k_cap` exponent. The floor slider (`k_floor`) is
completely unaffected -- it's a separate parameter, untouched by this
change, and still controls what k drops to once past the ramp.

Per the task's instruction not to create a second help block: the Max
Boost explanation was added to the **existing** collapsible "Finish-Bonus
Ramp" help text (the `kRampInfoPanel` div added in round (4) below) --
new sentences were appended to that one `helpText()` call, explaining
`k_cap = log2(max_boost)`, that the default 2.0x reproduces the old
hardcoded behavior, and that the floor is unaffected. The non-collapsible
`conditionalPanel` helpText just above the new slider (which already
described the 2x cap) was updated in place so it no longer claims the cap
is "exactly 2x" (now inaccurate) -- it instead points at the Max Boost
slider, without duplicating the longer explanation.

**Verification (exact-match checks, same style as `a4e6692`'s
ramp/floor verification):**
- Default `max_boost = 2.0`: `garret_k_cap()` returns `log2(2) = 1`
  exactly; `derive_k_from_finishes(2, ramp=2, floor_val=0.5, k_cap=1)` at
  `finishes=2` (the ramp cap, default ramp for this family) gives
  `k=1` exactly, same as the old hardcoded behavior. Via
  `shiny::testServer()`, a 2-finish veteran's `userTickets` value vs. a
  0-finish rookie's, both at `max_boost=2.0`, gave a ratio of exactly
  `2.0000000000` (not rounded-away-from-2) -- confirms the default
  reproduces today's behavior exactly, not approximately.
- `max_boost = 4.0`: `k_cap = log2(4) = 2` exactly; a 2-finish veteran's
  ticket count vs. the same rookie gave a ratio of exactly
  `4.0000000000` -- confirms the slider actually changes the realized
  multiplier, and by the predicted amount (`2^2 = 4`, not `2^(something
  else)`).
- `max_boost = 3.0`, `finishes = 10` (past the ramp, into the floor):
  `derive_k_from_finishes(10, ramp=2, floor_val=0.5, k_cap=log2(3))`
  returns exactly `0.5` -- confirms the floor is untouched by `max_boost`
  regardless of what the cap is, and the floor/rookie ticket ratio is
  exactly `2^0.5 = 1.41421356...` (matched to the ticket-formula's own
  display rounding, 1.41, in the `testServer` run; matched exactly via a
  direct call to `derive_k_from_finishes()`/`garret_k_cap()` bypassing
  that display rounding).
- Edge values `max_boost = 1.1` and `max_boost = 5.0` on real 2026 data:
  `base_data()$tickets` has no NA/Inf values at either extreme, and
  `assigned_data()` has no NA odds among `SelectionStatus == "Lottery"`
  rows -- confirms the generalization doesn't introduce degenerate
  tickets at the slider's range endpoints.

### Files touched

Only `app.R`. No changes to `lottery_projection.R` (it only ever consumes
an already-computed `k` value, so it needed no changes for the Max Boost
generalization) or any data file. Not merged to main, not pushed, not
deployed to shinyapps.io.

---

## 2026-10-13 (5) — Dashboard (app.R): year selector default corrected to 2026

**Status: local changes only, in a git worktree, NOT committed to main/pushed/deployed.**

Correction from Garret on entry (4) below: the previous round verified
`selected = "2025"` on `selectInput("year_select", ...)` and left it alone
as already-correct, but Garret actually wants the default to be **2026**,
not 2025. Changed `selected = "2025"` to `selected = "2026"` (line ~300 of
`app.R`). Re-rendered the real `ui` object (`as.character(ui)`) and
confirmed the served HTML now shows `<option value="2026"
selected>2026</option>`. One-line fix, verified the same way as last
round.

---

## 2026-10-13 (4) — Dashboard (app.R): fixed 3 UI issues Garret hit running the app in RStudio

**Status: local changes only, in a git worktree, NOT committed/pushed/deployed.**
Garret should review the diff and deploy himself.

Garret ran this worktree's app.R in RStudio (after the (3) decoupled-formula
entry below) and reported three UI problems. Investigated each before
touching anything, per usual practice on this branch (extend, don't
reimplement):

1. **"Default data year should be 2025, not whatever it currently
   defaults to."** Checked `selectInput("year_select", ...)` -- it already
   reads `selected = "2025"`, and no `updateSelectInput()` anywhere
   overrides it. Rendered the real `ui` object (`htmltools::doRenderTags`)
   and also ran the live app and curled its served HTML: both show
   `<option value="2025" selected>2025</option>`. **No code change was
   needed here** -- this was already correct in the (3) commit Garret was
   running. Likely explanation: Garret saw an older cached session, or
   conflated this with issue 2 below (see next item). Left as-is; verified
   working, not just assumed.

2. **"The ticket-formula display is static text... shows 2^(0+0+1) +
   2*log(0+0+1) no matter what."** Read `output$ticketFormula` closely: it
   already builds its string from `input$exp`, `input$mult`,
   `input$formula_family`, `input$odds_toggles`, and the Example Applicant
   Profile sliders (`apps`/`finishes`/`volunteer`/`trailwork`, via
   `derive_k_from_finishes()`), with a `switch()` arm per formula family
   including `garret_decoupled`'s `b^n * 2^(k+v+t)` shape -- fully dynamic,
   generic across all four families already. The catch: **every one of
   those sliders defaults to 0**, so on first load (before touching any
   slider) it renders exactly `Tickets = 2^(0 + 0 + 1) + 2 * log(0 + 0 +
   1)` -- precisely what Garret described. That's the formula correctly
   evaluated at the all-zero example profile, not a static string; it's
   indistinguishable from "hardcoded zeros" unless you actually move a
   slider. **No code change was needed here either** -- confirmed by
   running `shiny::testServer()` against the real server function (not a
   reimplementation) across 5 scenarios: `current` at defaults, `current`
   with apps=4/finishes=2/volunteer=7/trailwork=3 (text changed from the
   defaults case), `pure_power` at exp=4, `caleb` at exp=3/apps=3, and
   `garret_decoupled` at b=3/n=2/k=1/v=2/t=0.5 -- every family's displayed
   string correctly substituted the live values, and swapping
   `formula_family` alone (same example sliders) also changed the text.
   Logged here anyway, with the verification, since Garret's report named
   this as a problem and the fix is "move a slider and look again," not a
   code change.

3. **"Finish-Bonus Ramp explanation text should be collapsible."** This
   one was real: the `a4e6692` commit's helpText (the k ramp/floor
   explanation) rendered unconditionally, permanently taking up sidebar
   space. Fixed by reusing the EXACT toggle idiom already used for every
   other collapsible section in this app (`introPanel`, `avgOddsPanel`,
   `oddsPanel`, `oddsDistPanel`, `histAppsPanel`, `histFinPanel`,
   `projectionPanel`): wrapped the helpText in `hidden(div(id =
   "kRampInfoPanel", ...))` so it starts closed, and added an
   `actionLink("toggleKRampInfo", "ℹ️ More info on the ramp/floor shape")`
   bound to a new `observeEvent(input$toggleKRampInfo, {
   shinyjs::toggle(id = "kRampInfoPanel") })` in the server, right next to
   the near-identical `toggleIntro` observer. No new toggle mechanism
   introduced (no `bslib::accordion`, no `<details>`) -- this app already
   has one pattern for "collapsible section," so this just adds a seventh
   instance of it rather than an eighth kind of thing.

### Verification (all three, against the real app.R)

- Rendered the actual `ui` object to HTML (`htmltools::doRenderTags`) and
  separately launched the real app with `shiny::runApp()` on a local port
  and `curl`'d the served page -- both confirm `year_select` shows 2025
  selected, and show the new `toggleKRampInfo` link plus a
  `kRampInfoPanel` div with class `shinyjs-hide` (i.e. hidden by default,
  containing the "DROPS BACK DOWN to a floor" text, confirming the content
  survived the refactor and is only hidden, not deleted).
- Used `shiny::testServer()` against the real server function for issue 2,
  covering `current`/`pure_power`/`caleb`/`garret_decoupled` (4 of the 4
  families) at distinct slider settings, plus an explicit
  before/after-slider-move comparison within `current` and an explicit
  same-sliders-different-family comparison -- all showed the displayed
  formula text changing as expected, no family left static.
- Killed the temporary local app process after curling it; nothing left
  running.

### Files touched

Only `app.R`: added the `toggleKRampInfo`/`kRampInfoPanel` UI (sidebar,
"Finish-Bonus Ramp (k)" section) and its server `observeEvent`. No changes
to `lottery_projection.R` or any data file. Not merged to main, not
pushed, not deployed to shinyapps.io.

---

## 2026-10-13 (3) — Dashboard (app.R): added Garret's decoupled proposal as a selectable formula family

**Status: local changes only, in a git worktree, NOT committed/pushed/deployed.**
Garret should review the diff and deploy himself.

### What this is

Implements the `Tickets = b^n * 2^(k+v+t)` design from main's 2026-10-13
"Decoupled formula design; fact-checking Garret's draft reply to Caleb" log
entry as a fourth, selectable `formula_family` option in the dashboard
(alongside `current`/`pure_power`/`caleb` -- Caleb's own `4^n + n(k+v+t)`
proposal is untouched). `b` is NOT a new slider -- it reuses the existing
"Exponent / Base" slider every other family already shares, per the task's
explicit instruction, with a small `observeEvent(input$formula_family, ...)`
that nudges it (and `k_ramp`) to this family's own proposed defaults the
moment you select it. The `2^(...)` multiplier is a second, independent
base, ALWAYS fixed at 2 regardless of `b` -- its only job is bounding the
max "being a veteran" bonus at exactly 2x, by construction, per the
decoupling insight already worked out in that log entry
(`2^(k+v+t) == 2^k * 2^(v+t)`, so capping k alone is not broken by leaving
v uncapped in the same written exponent).

### k: reused the existing ramp/floor knob, just a different default

No new k-ladder was invented. `derive_k_from_finishes()` (built in this
worktree's earlier 2026-10-13 "generalized the finish bonus" commit,
`a4e6692`) already generalizes today's production k-rule into a
ramp/floor pair. For this family, the only change is the DEFAULT: the same
`observeEvent` above sets `k_ramp` to 2 (not 3) the instant you pick this
family, so the ladder becomes finishes 0/1/2/3+ -> k = 0/0.5/1/0.5(floor)
-- reaching the k=1 cap at 2 finishes, which is exactly what makes
`2^1 = 2x` the hard ceiling on the veteran bonus at 2 finishes. The
ramp/floor sliders stay visible and adjustable for every family, same as
before; this is a UI nudge on entry, not a second code path, and it does
NOT force the value back if you then move the slider yourself, nor does it
restore b/ramp to 2/3 when you switch away -- consistent with how this app
already treats every other shared slider (e.g. nothing resets "mult" when
you leave "current").

### v and t: new, independent scale/cap controls, only shown for this family

Added three new sidebar sliders (`v_scale`, `t_scale`, `t_cap`), inside a
`conditionalPanel` keyed to `formula_family == 'garret_decoupled'` so they
don't clutter the UI for the other three families, which don't use them.
The exponent contribution from service is `v/v_scale + min(t/t_scale,
t_cap)` -- volunteering uncapped (per Garret's explicit "sky high" request),
trailwork capped (per Garret's explicit "harder to verify and perhaps of
more variable quality in practice" reasoning).

**Defaults chosen, and why**, checked against the real `Volunteer_Points`/
`Extra_Trailwork_Points` distributions across all 4 data years (2023-2026):

- `v_scale = 4` (4 volunteer points = +1 in the exponent = another full 2x,
  matching the task's own suggested example). Checked against the data:
  median NONZERO volunteer total is only ~2.5-3.5 points across years (most
  applicants have 0), so a typical volunteer gets a modest ~1.5-1.8x bump,
  while the real tail is wide -- p99 is 14-25 points, max observed is 17-30
  -- giving multipliers from ~11x at p99 up to ~181x at the observed max
  (30 points / 2026's cap). That's genuinely "sky high" and uncapped, as
  asked, without needing a special-cased huge default scale.
- `t_scale = 8`, `t_cap = 0.5`. The cap value (0.5) is the task's own
  suggested example -- exactly what one race finish is worth, so no amount
  of trailwork can ever outweigh a single finish. The scale (8, saturating
  at 4 raw trailwork points) was chosen deliberately HIGHER than v_scale's 4
  -- i.e. each trailwork point earns only HALF the per-point exponent credit
  volunteering gets, on top of the hard cap -- so trailwork is doubly
  conservative (lower rate AND a ceiling), matching Garret's stated reason
  for treating it differently. Checked against the data: nonzero trailwork
  medians are ~1-1.25 points across years, so most real trailwork
  contributors (p50-p75) get real, graduated credit below the cap; only the
  heaviest contributors (roughly p85-p99+, well within the observed 0-10
  point range) are saturated. A naive `t_scale = 4` (matching v_scale) would
  have put the cap at just 2 raw points, saturating roughly HALF of all
  nonzero trailworkers immediately -- rejected as too aggressive to call
  "graduated," even though the end state (hard cap at 0.5) is intentional.
- Slider ranges: `v_scale`/`t_scale` 1-20 step 1 (min 1 to avoid a
  divide-by-zero), `t_cap` 0-2 step 0.25 (same step as the existing
  `k_floor` slider, range wide enough to push trailwork's cap well above
  one finish's worth if Garret wants to experiment with that).

### Wiring: no parallel calculation path

Followed the same pattern as the two prior rounds of work on this branch
(formula-family generalization, then k-ramp/floor generalization): extended
the ONE existing shared function at each layer, rather than adding a second
code path.

- `apply_service_toggles()` (app.R) gained `family`/`v_scale`/`t_scale`/
  `t_cap` parameters. For every other family it still returns exactly
  `volunteer + trailwork` (with the existing "drop trailwork" toggle),
  byte-for-byte the same as before. Only for `garret_decoupled` does it
  return the rescaled `v/v_scale + min(t/t_scale, t_cap)` instead -- this is
  the ONLY place v/t get rescaled; everywhere downstream just sees "the `s`
  argument whatever `formula_fn(n, k, s)` already expects," unchanged in
  shape.
- `build_ticket_formula()` (lottery_projection.R) gained one more `switch()`
  arm: `garret_decoupled = function(n, k, s) exp_val ^ n * 2 ^ (k + s)`. Same
  `(n, k, s) -> tickets` signature as every other family.
- Both call sites of `apply_service_toggles()` -- `base_data()` (real
  applicant pools) and `output$userTickets` (the Example Applicant Profile
  preview) -- now pass `input$formula_family`/`v_scale`/`t_scale`/`t_cap`
  through. `output$ticketFormula`'s live formula-text display got a new
  `switch()` arm showing the actual rescaled v/t contributions, so what's
  displayed always matches what's computed.
- The multi-year projection engine needed NO changes at all beyond the
  `build_ticket_formula()` arm above: `seed_groups_for_projection()` already
  reads its `s` straight off `base_data()`'s `service` column, which is
  already correctly family-rescaled by the time it gets there.

### Sanity checks (per task requirement 4)

Standalone checks of the formula math directly (not through Shiny):
- Rookie (k=0, s=0) at n = 0/1/2/3/5 under b=3: tickets = 1/3/9/27/243 =
  `b^n` exactly, as expected -- nonzero and sensible at every n.
- 2-finish veteran (k=1, the ramp=2 default's cap) vs. 0-finish (k=0) at the
  same n, s: ratio is exactly 2.0000 at n = 0, 2, and 4 -- confirms the 2x
  veteran cap holds regardless of n, by construction (`2^k` factors out of
  `2^n`... no, out of `2^(k+s)`, independent of the `b^n` term entirely).
- Large v (`v_scale=4`): v=0/4/8/20/30 -> multiplier vs. v=0 of
  1x/2x/4x/32x/181x -- confirms "sky high" is not accidentally capped; grows
  without bound as v grows.
- Large t (`t_scale=8, t_cap=0.5`): t=0/2/4/8/10/100/100000 -> multiplier
  1.00x/1.19x/1.41x/1.41x/1.41x/1.41x/1.41x -- confirms saturation at the
  cap (`2^0.5 = 1.414x`) by t=4 and staying there regardless of how large t
  gets afterward.

Then `shiny::testServer()` against the REAL app.R (not a reimplementation),
with `formula_family = "garret_decoupled"`:
- All 4 data years (2023-2026) at this family's defaults (`exp=3, k_ramp=2,
  k_floor=0.5, v_scale=4, t_scale=8, t_cap=0.5`): `base_data()$tickets` has
  no NAs, no non-positive values, on every year; `assigned_data()` has no
  NA odds for any `SelectionStatus == "Lottery"` row; every existing output
  (`ticketFormula`, `userTickets`, `kRampPlot`, both odds table pairs, all
  4 histograms, both odds-dist scatter plots, `autoSnapshot`) rendered
  without error on every year.
- Extreme slider combination (2026 data, `exp=5, k_ramp=6, k_floor=0,
  v_scale=1, t_scale=20, t_cap=2`, plus every discrete-rule toggle turned on
  at once and Monte Carlo odds): no NAs, no crashes; max ticket count
  reached ~1.3e8 (an extreme-but-finite number, as expected from stacking
  every slider at its extreme simultaneously) and all outputs still
  rendered.
- Degenerate scale values (`v_scale=1, t_scale=1, t_cap=0`, which would be
  `0/0 = NaN` if `trailwork` could be 0 AND `t_scale` could be 0 -- guarded
  against by the slider's own `min = 1`): confirmed `is.finite()` holds for
  every ticket value.
- A real `shiny::runApp()` launch on a local port with this family selected
  also returned HTTP 200.

The only warnings seen anywhere in this testing were the pre-existing,
already-documented-as-out-of-scope cosmetic warning from the 2026-10-12 log
entry ("Monte Carlo layer draws even in Deterministic mode, all-NA, dropped
by ggplot with a harmless warning") -- not something this change introduced
or needed to fix.

### Left for Garret to review before deploying

- The choice of `t_scale = 8` (vs. matching `v_scale`'s 4) is a judgment
  call, not something Caleb specified -- flagged above with the reasoning
  and the data check that motivated it; easy to change via one slider
  default if Garret disagrees.
- As with the k-ramp/floor work, the `observeEvent` that nudges `exp`/
  `k_ramp` to this family's defaults only fires going INTO this family, not
  coming back out -- so switching to `garret_decoupled` and back to
  `current` in the same session can leave `exp`/`k_ramp` at 3/2 instead of
  today's production 2/3, unless you reset them yourself. Not a bug in the
  new family's own math, just a minor shared-slider UX wrinkle worth
  knowing about if demoing both back-to-back for Caleb.

---

## 2026-10-13 — Dashboard (app.R): generalized the finish bonus (k) into a ramp/floor knob

**Status: local changes only, in a git worktree, NOT committed/pushed/deployed.**
Garret should review the diff and deploy himself.

### What this is

Caleb's "lotto 2.0" proposal raised the Hardrock 100 concern: at Hardrock,
10+-time finishers get near-guaranteed entry and newcomers have almost no
chance, which Garret considers ethically undesirable here. The current
formula already guards against that via the `k` (weighted finishes) term,
and Garret confirmed its piecewise shape -- k = 0/.5/1/1.5 for 0/1/2/3
finishes, then DROPS BACK DOWN to 0.5 for 4+ finishes -- is deliberate, not
a bug: it caps the maximum lifetime benefit a mega-veteran can ever get, so
a 10-time finisher earns no more ticket benefit than a 1-time finisher.

That piecewise rule collapses to one formula:

```
k(finishes) = 0.5 * min(finishes, RAMP),  if finishes <= RAMP
k(finishes) = FLOOR,                       if finishes >  RAMP
```

with today's production values RAMP = 3, FLOOR = 0.5. Added two sidebar
sliders (`k_ramp` 1-6, `k_floor` 0-1.5 step 0.25) so Garret/Caleb can
experiment with this shape directly, a small always-visible plot
(`output$kRampPlot`, finishes 0-10) comparing the chosen shape against
today's production rule side by side, and wired `derive_k_from_finishes()`
(now taking `ramp`/`floor_val` params, defaulting to today's values) into
every place that already computed k from a finish count -- `base_data()`
(the real applicant pools), the sidebar's "Example Applicant Profile"
(`ticketFormula` / `userTickets`), and therefore the multi-year projection
engine too, which already reads `k` off of `base_data()`'s output. No
second formula path was added; everything downstream (tickets, odds
tables, plots, projections) just sees a different `k` column when the
sliders move. Defaults reproduce today's exact rule -- verified
`k_ramp=3, k_floor=0.5` on 2026 data gives back `Weighted_Finishes` exactly
(`max(abs(sort(k) - sort(Weighted_Finishes))) == 0` via `testServer()`).

### The two-finish-count discrepancy (investigated as part of this)

The task flagged a real puzzle: 2026's official `Weighted_Finishes` field
has only 4 people (all men) at its max-bonus tier (1.5, i.e. 3 finishes),
but `lottery_panel.csv`'s `panel_prior_wins` shows far more people with
"3 lifetime wins" (10 men / 6 women) and "4+ lifetime wins" (3 men / 1
woman). Both counts checked out exactly against the data. The question was
which one is the right raw input for the new `k()`.

**Verified `panel_prior_wins` is the wrong field** -- despite the name, it
does not track race finishes. Cross-tabbing it against the panel's own
`status` history shows it tracks (almost exactly, modulo a small
pre-2020 offset) how many times someone was ever **selected** into the
race (`status %in% c("drawn","preselect")`), not how many times they
**finished** it:

```
panel_prior_wins - cumulative_times_selected_before_this_year
  0: 4657 rows   1: 117 rows   2: 8 rows   (never negative)
```

whereas cross-tabbing it against actual finishes (`ran == TRUE & result ==
"finished"`) is much messier and has far more slack. The giveaway: every
2021 entrant preselected via a "Covid Rollover" `preselect_reason` (i.e.
their 2020 race was cancelled and they were rolled over -- they never
ran it) already shows `panel_prior_wins = 1`. ~30% of people who start the
2020-2026 field don't finish (613 finishes out of 879 starts in the panel),
so `panel_prior_wins` systematically overstates true finishes and would
credit DNFs/no-shows as if they were veterans -- exactly backwards for a
formula whose entire point is capping *finish*-based benefit. Using it
would make the Hardrock-stacking problem worse, not better.

**Used instead: a reconstructed raw finish count**, built from the panel's
own `ran`/`result` fields (`ran == TRUE & result == "finished"`, counted
per `runner_id` for years strictly before 2026) --
`reconstruct_2026_raw_finishes()` in `app.R`. This disambiguates the one
place `Weighted_Finishes` is genuinely lossy: its 0.5 bucket is worn by
*both* 1-time finishers and 4+-time veterans alike (today's floor hides
exactly the distinction a wider ramp needs). Checked this reconstruction
against `Weighted_Finishes` directly: every unambiguous bucket
(`Weighted_Finishes` 0, 1, 1.5 implying 0, 2, 3 raw finishes) has a
panel-observed finish count <= the implied raw count, with the small gap
fully explained by pre-2020 finishes the panel window (2020-2026) can't
see -- a clean, structurally consistent result, unlike `panel_prior_wins`.
Of the 100 2026 entrants in the ambiguous 0.5 bucket, the panel resolves 4
of them (3 men / 1 woman -- the same `panel_prior_wins`-based count the
task description used as a sanity check, reached here by a different and,
per the analysis above, more defensible route) as true 4+/5-time
finishers; the rest default to "1 finish" (the modal case). For
2023-2025 data, which already carries a true raw count under
`Previous_Finishes`, none of this reconstruction is needed -- it's used
for the parametrized `k()`'s input unchanged.

Because the reconstruction only matters to break the 0.5 bucket apart, and
every person in that bucket still lands back on `FLOOR` under the default
`RAMP = 3` regardless of whether they're reconstructed as exactly 4 or 5,
the default-reproduction guarantee holds regardless of any remaining
uncertainty in the reconstruction itself.

**Open item for Caleb/the developer:** worth asking the lottery site's
admin export to include a raw lifetime finish count directly (or rename
`panel_prior_wins` / clarify what it tracks) -- reconstructing it from
`ran`/`result` history works but is more fragile than having the real
number.

### Testing

`shiny::testServer()`: confirmed `k_ramp=3, k_floor=0.5` (defaults)
exactly reproduce `Weighted_Finishes` on 2026 data; confirmed moving the
sliders changes `k`, `tickets`, and downstream odds on years where
raw finishes exceed the new ramp (2026, 2024, 2023) and correctly has *no*
effect on 2025 (verified separately: no 2025 applicant has more than 3 raw
finishes, so widening the ramp past 3 has nothing to bite on that year --
not a bug); rendered every existing output (`kRampPlot`, `ticketFormula`,
`userTickets`, both odds table pairs, all four histograms, both odds-dist
scatter plots, the snapshot/stats text) with both default and extreme
(`k_ramp=6, k_floor=0`) slider settings -- all rendered without error, and
the resulting `k` column at the extreme setting (0, 0.5, 1, 1.5, 2, 2.5 for
raw finishes 0-5) matched the formula by hand. Also did a real
`shiny::runApp()` launch on a local port and confirmed HTTP 200.

---

## 2026-10-13 — Dashboard (app.R): fixed "Ticket vs Odds" points piling up at 100%

**Status: local changes only, in a git worktree, NOT committed/pushed/deployed.**
Garret should review the diff and deploy himself.

### Bug report

Garret noticed an unexpectedly large number of the "Distribution of Odds
(Tickets vs Odds)" dot plots' Monte Carlo-simulated points sitting at or
near 100%, when only applicants with enormous ticket counts relative to the
pool should ever approach certainty.

### Root cause: category error, not an odds-math bug

`oddsDistW`/`oddsDistM` plot `assigned_data()` for the gender with **no
filter on `SelectionStatus`**. But `assigned_data()` hard-sets
`Odds_Exact <- 1` / `Odds_MC <- 1` for every `"Auto-Selected"` row and
`<- 0` for every `"Removed"` row -- these are categorical overrides, not
outputs of `calc_lottery_odds()`/`simulate_odds()` at all (those two
functions are only ever called on `SelectionStatus == "Lottery"` rows).
`"Auto-Selected"` covers two real things: (a) 2026 preselects (29 M / 11 F,
*always* marked this way whenever 2026 data loads, independent of any
slider -- see the 2026-10-12 entry below) and (b) anyone qualifying under
the sidebar's "Guaranteed-entry rule" (`auto_at`) when one is active. With
no filter, every one of those applicants got plotted as a point at exactly
y = 100% in the *same* "Direct"/"Monte Carlo" series as genuinely-drawn
applicants, at whatever (often perfectly ordinary) ticket count their
profile happened to produce -- nothing to do with having an enormous
ticket count.

Quantified with a standalone reproduction (`base_data()`/`processed_data()`
logic re-run outside Shiny against `2026HLdata.csv`): with the 3rd-try
guarantee (`auto_at = "2"`) active on 2026 men, **17.1% of all points that
would be plotted (160 of 935) were hard-set to 100% this way** -- and their
ticket-count range (median 8, up to 45) overlapped the *same* range as
genuinely-drawn lottery applicants (median 2, up to ~11), confirming these
weren't legitimately-high-ticket people, just guaranteed-in people with
ordinary ticket counts. Even with no `auto_at` rule at all, 2026 preselects
alone contaminate 29 men's / 11 women's points every time 2026 data is
viewed.

Checked the other hypotheses and ruled them out:
- **Not a Monte Carlo denominator bug.** `simulate_odds()` correctly
  computes P(drawn in one simulated draw) -- `counts[picks] <- counts[picks]
  + 1` per rep, divided by `n_sim` at the end -- not P(ever drawn across
  reps). Confirmed `calc_lottery_odds()` and `simulate_odds()` agree closely
  on the real `SelectionStatus == "Lottery"` subset.
- **Not a small-pool mean-field artifact.** Restricting to genuine
  `"Lottery"`-status 2026 men (906 of them, 95 picks, the default formula),
  the *highest* odds anyone legitimately reaches is ~72%
  (`sum(calc_lottery_odds(...)) == 95` as the sanity check, matching
  `simulate_odds()` to within simulation noise) -- nowhere near 100%, and
  nobody is close. So "legitimately high odds from legitimately high
  tickets" was not happening anywhere in the data checked; every point at
  or near 100% was a categorical override leaking into the chart.

### Fix

Filter both plots to `SelectionStatus == "Lottery"` before plotting --
this chart's whole purpose is comparing the two *draw-probability*
calculation methods against each other, which is meaningless for
applicants who bypass the draw entirely. Added a subtitle/caption to each
plot reporting how many applicants were excluded, so the exclusion is
visible rather than silent (Caleb/Garret can still see e.g. "160 of 935 men
excluded" and know the guarantee rule is doing a lot of work, just not on
this particular chart).

### Related bug found via regression testing (same code path)

While testServer-regression-testing the fix across all 4 years x 4
`auto_at` settings x 2 odds methods, found that when the guaranteed-entry
tier already equals or exceeds `Nm`/`Nw` on its own (`n_picks_m`/`n_picks_w`
computed as 0), the remaining genuine `"Lottery"`-status applicants were
left at `Odds_Exact`/`Odds_MC`'s `NA_real_` default instead of their true
value, which is exactly 0 (nobody is left to draw). ggplot silently drops
NA points, so this wasn't the reported "piling up at 100%" symptom, but
it's the same code region (`assigned_data()`'s picks<=0 branch, previously
missing) and is wrong in the same spirit -- fixed by setting
`Odds_Exact[idx] <- 0; Odds_MC[idx] <- 0` when `length(idx) > 0` but
`picks <= 0`. Reproduces with 2026 men + `auto_at = "2"` (3rd try): 775
genuine lottery men, all correctly 0%, zero `NA`s, instead of 775 silently
dropped `NA` points.

### Testing

Standalone `Rscript` reproduction against `2026HLdata.csv` (outside Shiny)
to quantify the contamination and separately confirm the mean-field/Monte
Carlo odds themselves are not the problem (see Root cause above). Then
`shiny::testServer()` regression across all 4 data years x all 4 `auto_at`
settings (`none`/`2`/`3`/`4`) x both `deterministic` and `mc1000` odds
methods, asserting for each: every plotted point's relevant odds column is
non-`NA` and <= 1, and every plotted row's `SelectionStatus` really is
`"Lottery"` (nothing categorical leaked through the new filter). Also
rendered `output$oddsDistM`/`output$oddsDistW` directly in each scenario to
confirm no rendering errors. All scenarios passed after both fixes above.

### Does this change how the dashboard's other plots should be read?

No -- this was specific to `oddsDistW`/`oddsDistM`. The "Expected # Picked"
bar charts (`histW`/`histM`/`finHistW`/`finHistM`) correctly include
Auto-Selected/Removed applicants' hard-set odds in their `sum()`, because
those charts are about total expected picks across *everyone*, guaranteed
or not -- excluding the guaranteed tier there would under-count real
picks. Only the tickets-vs-odds scatter, whose specific job is comparing
the two probabilistic-draw calculations against each other, needed the
exclusion. The pre-existing cosmetic "Monte Carlo layer draws even in
Deterministic mode, all-NA, dropped with a harmless warning" issue noted in
the 2026-10-12 entry is unrelated and still not fixed (out of scope here
too).

---

## 2026-10-12 — Dashboard (app.R): fixed 2026 data crash, added interactive knobs

**Status: local changes only, in a git worktree, NOT committed/pushed/deployed.**
Garret should review the diff and deploy himself.

### Update: two issues Garret hit running the app in RStudio

- **"error: incorrect number of probabilities" in the Monte Carlo odds
  method.** This is a classic R footgun, pre-existing in `simulate_draw()`
  (not introduced by this session's other changes): `sample(x, 1, prob =
  probs)` behaves differently when `x` has length 1 -- R treats a
  length-1 *numeric* `x` as "draw from `1:x`", not "this one candidate
  already identified," so a length-1 `prob` then doesn't match the
  length R expects internally and it throws. This fires whenever a draw
  runs all the way down to exactly one remaining candidate -- i.e.
  whenever "Number of Men/Women to Pick" is close to or exceeds the
  "Lottery"-eligible pool for that year. Fixed by special-casing
  `length(remaining) == 1` to take that candidate directly instead of
  calling `sample()` at all. Verified with direct unit tests of
  `simulate_draw()`/`simulate_odds()` at the exhaustion boundary (pools of
  length 1, 2, 5, 6, with exact/over-asked pick counts, and a zero-ticket
  case), then through the full app pipeline forcing exhaustion on the
  smallest real pool (2023 women, N=151) across all 3 formula families x
  all 4 automatic-entry thresholds, then a happy-path regression check
  (realistic Nm/Nw defaults, no forced exhaustion) across all 4 years --
  all passed. (Noted but out of scope: `simulate_draw()`'s loop-based
  approach is O(picks x pool) per replication and gets slow near full-pool
  exhaustion; CLAUDE.md documents a faster exact method,
  `order(rexp(N)/tickets)[1:n_picks]`, already used in `cohort_sim.R`,
  that doesn't have this bug at all -- worth swapping in if Monte Carlo
  speed becomes a real problem, not done here to keep this fix minimal.)
- **Side-by-side Women/Men columns had no header.** The two
  `fluidRow(column(6, ...), column(6, ...))` blocks under "Lottery Odds
  Summary" and "Detailed Odds" (the `avgOddsW`/`avgOddsM` and
  `oddsW`/`oddsM` DataTables) had nothing distinguishing which side was
  which pool -- unlike the plots further down, which already had ggplot
  titles. Added "Women (F)" / "Men (M)" headers above both table pairs,
  and added matching "Women"/"Men" plot titles to `histW`/`histM` and
  `finHistW`/`finHistM`, which had the same ambiguity (only distinguished
  by bar color).

### Bugs found and fixed in `app.R`

- **Selecting "2026" in the Data Year dropdown crashed the app outright.**
  `base_data()` unconditionally expected a `Previous_Finishes` column, but
  the 2026 export doesn't carry one -- it supplies the already-weighted `k`
  value directly under `Weighted_Finishes` (see this file's 2026-09-14
  entry). Now branches on which column is actually present.
- **40 "denied" 2026 applicants have no pool assignment at all**
  (`Lottery Pool` is `NA` for all of them -- they were rejected before ever
  being assigned a pool). Left in, any logic that counts people by gender
  (e.g. the new automatic-entry rule below) silently produces `NA` instead
  of a slot count. Now excluded in `base_data()`, matching
  `cohort_sim.R`'s `load_pool_2026()`, which already excludes them.
- **2026 preselects (29 M / 11 F) were competing in the ordinary lottery
  pool** instead of being treated as already-guaranteed, unrelated to the
  ticket formula -- inconsistent with this log's own "125 per pool incl.
  pre-selects -> 96/114 lottery picks" framing. Now marked
  `SelectionStatus == "Auto-Selected"` up front, same as a guaranteed-entry
  rule, so `Nm`/`Nw` sliders correctly mean lottery-only slots.
- Removed a duplicated `checkboxInput("no_firsttime_zero", ...)` (same
  input registered twice, copy-paste artifact).
- `textOutput("avgAppsStats")` / `textOutput("avgFinishesStats")` existed
  in the UI with no server-side `renderText` behind them (rendered blank).
  Implemented both.
- Removed `calc_deterministic_odds()`, a dead function (never called --
  `assigned_data()` calls `calc_lottery_odds()` directly) that also did a
  pointless `digest::digest()` into an attribute nothing ever read; trimmed
  the same dead pattern out of `memo_simulate_odds()`.
- Confirmed `calc_lottery_odds()`'s recursion already matches this file's
  documented September 2026 fix (survival is not double-counted) --
  no change needed there.
- `checkboxGroupInput("odds_toggles", ...)` ("Drop trailwork", "Drop log
  and +1") existed in the UI but `input$odds_toggles` was never read
  anywhere in the server -- wired both up (see `build_app_formula()` /
  `apply_service_toggles()` in `app.R`).

### New interactive knobs

Per Garret's request, audited the existing UI first rather than adding
parallel controls:

1. **Formula selector -- extended existing controls.** The `exp`/`mult`
   sliders already let you vary the current formula's base and service
   multiplier; they could not express a formula with no service term at
   all (e.g. `3^(n+k)`) or Caleb's proposal. Added one
   `selectInput("formula_family", ...)` (current / pure power / Caleb)
   that reuses the existing `exp` slider as the base for all three
   families, rather than adding a second base control. Shared with the new
   projection engine via `lottery_projection.R`'s `build_ticket_formula()`.
2. **Automatic-entry guarantee -- generalized an existing control.**
   `radioButtons("threeplus_rule", ...)` already implemented a guarantee,
   hardcoded at n>=3 ("3+ year applicant"). Replaced with
   `selectInput("auto_at", ...)` (3rd/4th/5th try, i.e. n>=2/3/4),
   preserving the old n>=3 behavior as one of the choices, plus a small
   always-on "Guaranteed-Entry Snapshot" text block showing how many
   applicants already qualify vs. slots available for whichever threshold
   is selected -- no projection/button needed for that part, it's cheap.
3. **Growth-rate scenario selector -- new** (10% / 25% / 30% per year,
   matching `cohort_sim.R`'s three scenarios).
4. **Year-3-convergence view -- new.** A chart comparing current vs.
   base-3 vs. base-4's cumulative "persistent rookie" odds by year, to
   make visible in the dashboard itself that the three formulas are nearly
   indistinguishable through year 3 and only diverge from year 4 on.

(3) and (4), plus a companion "when does the guarantee become
oversubscribed" chart for (2), are powered by a new file,
`lottery_projection.R`: a fast, deterministic (expected-value, not Monte
Carlo) multi-year projection engine, since the real `cohort_sim.R`
simulation takes ~3 minutes and can't sit behind a dashboard slider. It
tracks population by `(n, k, s)` group instead of by individual, which
is mathematically identical to the individual-level recursion when
everyone in a group is interchangeable, and runs in milliseconds.
**Deliberately simplified** relative to `cohort_sim.R` (see that file's
header comment for the full list): no dormant-reservoir/comeback
modeling, new rookies modeled as one homogeneous k=0/s=0 group, no
service-point accumulation, fixed (non-adjustable) retention rates taken
from this log's panel-derived figures. This makes it systematically
*optimistic* relative to this log's dormancy-adjusted numbers -- use
`cohort_sim.R` for anything that needs to match this write-up exactly.
Validated against this log's first-pass cohort-sim table (before the
dormancy revision) and landed within a few points on every formula/year
(e.g. base 4 at year 5: 86% here vs. 89% there), with the year-3
convergence point holding even tighter (19-21% here vs. 22-24% there).
Both the new engine's outputs and all 2026 data use the same real
person-level data already used to run the Monte Carlo odds elsewhere in
the app; nothing synthetic was introduced.

Projections are gated behind an explicit "Run multi-year projection"
button (`eventReactive`, not `reactive`) so an 8-year loop doesn't re-run
on every slider tick, per this file's RAM/speed guidance.

### Testing

All packages (`shiny`, `dplyr`, `DT`, `bslib`, `ggplot2`, etc.) loaded
fine in this environment (R 4.3.3) -- the "library mismatch" gotcha noted
elsewhere in this file did not apply here. Tested with `shiny::testServer()`
(simulated inputs, no browser) across all 4 data years, all 3 formula
families, all 4 automatic-entry settings, and the projection button; also
did a real `shiny::runApp()` launch on a local port and confirmed it serves
HTTP 200. The `testServer` run is what surfaced the "denied" applicants'
`NA`-gender bug above -- it wasn't visible just from reading the code.

### Left for Garret to review before deploying

- The projection engine's simplifications (no dormancy, homogeneous
  rookies) are a deliberate speed/accuracy tradeoff for an interactive
  tool; if the exact dormancy-adjusted numbers matter for a given
  conversation with Caleb, point him at this log / `cohort_sim.R` instead.
- Didn't touch the pre-existing cosmetic warning where the "Ticket vs
  Odds" scatter plots always draw a "Monte Carlo" layer even when
  Odds Calculation Method is "Deterministic" (all-NA, silently dropped by
  ggplot with a harmless warning) -- out of scope for this pass.
- Growth rate and automatic-entry threshold are dashboard knobs; the
  underlying retention rates are not (kept as fixed, documented constants)
  to keep the UI focused on what this conversation specifically asked for.
---

## 2026-10-13 (2) — Decoupled formula design; fact-checking Garret's draft reply to Caleb

Continuation of same-day work: designed the `b^n * 2^(min(1,k)) * c^(v+t)`-style
decoupled formula (separate base for n-steepness vs. a hard-capped
veteran/finish multiplier vs. an optionally-uncapped service multiplier --
see math below), fact-checked Garret's near-final draft reply to Caleb against
the real data, and corrected a mistake of my own in that fact-check.

**Decoupling insight.** Caleb's two-term proposal (`4^n + n(k+v+t)`) fails two
ways: numerically it's a no-op vs. `4^(n+k)` (nearly identical odds at every
n), and it's zero at n=0 so trailwork does nothing for first-time applicants,
then grows unboundedly for veterans -- the inverse of what "reward service
fairly" should look like. An additive `(n+1)` term fixes the n=0 dead zone
but overcorrects: a single service point then swamps a rookie's tiny ticket
base (2x) while being nearly invisible to a high-n veteran (1.06x), because
the bonus term grows linearly while the `4^n` base grows exponentially under
it. Any additive-on-top-of-exponential term has this problem.

The clean fix is to decouple onto a second, independent base entirely:
`Tickets = b^n * 2^(f(k,v,t))`, where `b` controls only how steeply waiting
matters (year-3 cohort convergence is ~23% regardless of b = 2, 3, or 4 --
confirmed again below -- so there's no backlog-clearing reason to prefer a
higher b; it's a political/visual choice about curve steepness, not a
substantive one), and the second factor is a *flat* multiplier on top,
independent of n. With `f = min(1, k)` (k capped at 1, e.g. via steps
0.5/0.75/1 over 3 finishes then reset to 0.5 forever), the veteran-specific
multiplier is hard-capped at exactly `2^1 = 2x`, by construction, matching
Garret's explicit design goal ("doubling is the ideal max benefit for being a
vet") -- and critically, since `2^(k+v+t) = 2^k * 2^(v+t)` by the laws of
exponents, k's cap bounds *only* the finisher-specific slice. Adding
uncapped v/t terms into the same written exponent does NOT break that cap --
it just rides a second, genuinely separate multiplicative factor. (I got this
backwards once in live fact-checking -- see "Mistake" below.)

**Fact-check of Garret's draft reply to Caleb.** Verified against the data:
the n-based odds table (99/27/5 men at n=2/3/4, matching `load_pool_2026()`
exactly), the 5-year cumulative P(in) table for all three bases (confirmed by
rerunning: current 6/14/23/35/49%, base3 3/11/23/43/68%, base4 2/9/23/49/80% --
exact match), and the auto-entry break years (2029-30 for try-4, 2032-33 for
try-5). Two real corrections surfaced and were sent back to Garret:
- "4^ makes it harder to get in by year 3" doesn't match the rerun or his own
  table -- year 3 is a near-exact three-way tie (23.1/23.1/23.3%). The honest
  framing is worse at years 1-2, roughly even at year 3, better at years 4-5
  for higher bases.
- "Veterans will have 3x/4x odds" under base 3/4 overstates the typical case:
  79% of finishers have exactly 1 finish (k=0.5), whose mechanistic multiplier
  is `base^0.5` (1.73x under base3, 2.00x under base4) -- the full 3x/4x
  figure only applies to the smaller 2-finish (k=1) group.

**Mistake (logged so I don't repeat it -- see `[[feedback-dont-overliteral-caps]]`
in my memory system):** I flagged Garret's draft as internally inconsistent --
"k maxes at 1 so veterans can't exceed 2x" next to "v should go sky-high,
uncapped" -- treating "2x cap" as a claim about the *combined* `2^(k+v+t)`
total. It isn't; it's scoped to the k-sourced factor alone, and
`2^k * 2^(v+t)` cleanly isolates that regardless of how large v+t gets. No
contradiction existed. Garret (correctly) called this out as over-literal
interpretation -- the same mistake, in miniature, as an earlier exchange this
same day where I treated "veterans doing trailwork" as some suspicious
causal-fairness problem instead of just two independent facts about a person.
Lesson: before flagging a design statement as internally inconsistent, do the
algebra / isolate the component the claim is actually scoped to, rather than
pattern-matching "capped" against "uncapped" in the same paragraph.

---

## 2026-10-13 — Caleb's full email, auto-entry refinements, dashboard debugging

### Bottom line

- **Got Caleb's actual email** (not just the 2026-09-14 paraphrase). Saved
  verbatim as `caleb_email_2026-09.md`, gitignored (personal correspondence,
  not for the public repo). Paraphrase holds up; extra, non-obvious detail:
  Garret had already suggested base 3 to Caleb before this email; Caleb's
  rationale for the two-component split (`4^n` + booster) is to keep "prior
  apps since reset" simple and front-and-center; his NB proportional-floor
  idea has a concrete worked example (2% of applicants -> >=2% of draw);
  refund changes need Kelsey's (half-owner) sign-off; he wants outside
  ethical input on the NB question, is only putting numbers on the table.
- **5th-try guarantee (n>=4), run for the first time against the
  panel-based model**: oversubscribes in **2032** (96 literal slots) /
  **2033** (118 effective slots) at 25% growth -- about 3 years more
  runway than the already-logged 4th-try guarantee (n>=3), which breaks
  2029/2030. See "Automatic-entry rule" section below for both thresholds
  side by side.
- **Year-3 convergence, re-verified at higher precision (200 reps):**
  current/base3/base4 land at 23.27% / 23.28% / 23.15% for a 2027 rookie
  -- close, not exactly equal; the "23% across the board" framing from the
  first-pass table is a rounding coincidence, not an identity. Still a
  real, structural finding (driven by fixed slots/year + most ticket mass
  going to the existing high-n backlog regardless of base), just don't
  oversell its precision to Caleb.
- **The backlog benefits immediately, no simulation needed.** Applying
  `3^(n+k)`/`4^(n+k)` to the actual 2026 pool (one year, no growth
  modeling) lifts today's 131 men at n>=2 right away: n=2 odds 19.4% ->
  24.5% -> 26.3%; n=3: 32% -> 48% -> 57%; n=4: 52% -> 77% -> 87%. This is
  a direct transfer from this year's rookie slots (36 -> 21 -> 13), not a
  multi-year effect -- useful to separate from the "does it help *future*
  rookies" question (it doesn't, see year-3 convergence above).
- **Spawned a background agent ("dashboardguy") to debug and extend
  `app.R`.** Its work is on a separate branch, `worktree-agent-a58abef50e243d5a8`,
  committed but not merged to main or deployed -- see that branch's own
  `ANALYSIS_LOG.md` entry (2026-10-12) for the full write-up: fixed a 2026
  data crash, a Monte Carlo `sample()` bug, unlabeled Women/Men columns,
  and added formula/auto-entry/growth-rate/year-3-convergence knobs to the
  dashboard. Left for Garret to review and merge/deploy himself.

### Automatic-entry rule, both thresholds, panel-based model, 25% growth

Share of men's slots claimed by the automatic tier, by year:

| Rule | 2027 | 2028 | 2029 | 2030 | 2031 | 2032 | 2033 |
|---|---|---|---|---|---|---|---|
| 4th-try-and-up (n>=3), 118 slots | 50% | 54% | 81% | **128%** | | | |
| 4th-try-and-up (n>=3), 96 slots | 61% | 69% | **106%** | | | | |
| 5th-try-and-up (n>=4), 118 slots | 11% | 16% | 23% | 37% | 58% | 93% | **135%** |
| 5th-try-and-up (n>=4), 96 slots | 14% | 20% | 31% | 50% | 80% | **121%** | |

Real-data cross-check on the 2026 pool itself: of men already at n=3 (4th
try), 12/28 (43%) weren't even waitlisted this year (6 drawn, 9
waitlisted, 1 preselect); of men at n=4 (5th try), 0/5 were lost outright
(2 drawn, 3 waitlisted) -- today's 4th-try cohort is still getting
meaningfully worse treatment than the odds table alone suggests, which is
part of why the 4th-try guarantee has so little runway before 100%.

### Non-binary applicants (Caleb's point 3) -- mechanism only, not the ethics

Caleb's two options: (1) separate NB pool, fixed floor of 4 guaranteed
spots; (2) NB stays in chosen binary pool, with a proportional floor
(NB's share of that pool's draw >= NB's share of that pool's applicants).
No NB applicant-count data exists anywhere in this repo or the public API
(gender fields are private) -- this is the real blocker, not the choice
of mechanism. Mechanically: option 2 is not the status quo ("just compete
in your chosen pool") -- it's an active, enforced minimum on top of it,
using the same reserved-slot mechanism the software already uses for
`Pro Runner`/`Legacy Runner`/etc. Without an enforced floor, NB
applicants' share of the draw is not guaranteed to match their share of
applicants, and probably runs below it for the same structural reason
rookies are underrepresented in the draw generally (no accumulated
tickets). Fixed quotas (option 1) risk a self-identification incentive if
sized generously relative to actual (unknown) NB demand, and go stale the
same way the current base has. Recommend getting the real NB count from
Caleb before sizing either option; deferred the ethical weighting
question to the outside group Caleb already said he wants to involve.

### Draft reply to Caleb, point 1 (base exponent) -- reviewed

Caught before it went out: draft cited the superseded first-pass cumulative
table (base4/yr5 at 89%, should be 80%; base3/yr5 at 75%, should be 68%)
and an unfilled "X men already applying 3+ times" -- confirmed X = 131
directly from the 2026 data. Suggested leading with the headcount argument
(131 men at n>=2 vs. 96 slots/year -- true regardless of any model) rather
than the "higher base = worse for rookies, that's what we want" tradeoff
framing, since the headcount point is unimpeachable and the tradeoff
framing risks reading as something tunable. Added the 2030-cohort numbers
(yr3: 9%/7%/6% current/base3/base4; yr5: 22%/29%/32%) so the reply doesn't
imply picking a base solves lottery creep once and for good.

---

## 2026-09-14 — 2027 lottery redesign: data, odds bug, cohort simulation

### Bottom line (as of end of day)

- **Data:** `lottery_panel.csv` is the authoritative source — every application
  2020–2026 by `runner_id` with outcome and whether they ran, pulled from the
  lottery site's public APIs. `2026HLdata.csv` is the 2026 pool in app format.
- **Odds bug:** `app.R`'s "exact" odds double-counted survival; fixed. Sum of
  odds must equal picks — use that check.
- **The formula can't shorten the queue.** ~118 men/yr get in (96 drawn + ~22
  off the waitlist). A steeper base (3 or 4) makes the wait orderly, not
  shorter. Base 4 gets a persistent 2027 rookie to 23% by year 3, 80% by
  year 5; for a 2030 rookie, 6% and 32%. Caleb's `4^n + n(k+v+t)` is a no-op
  vs `4^(n+k)` — put service and finishes in the exponent with caps instead.
- **Automatic entry on the 4th try** is ~50% of men's slots in 2027, ~80% in
  2029, and over 100% by 2030 (2029 if people respond to the guarantee).
  3rd-try is infeasible from day one.
- **Overlooked levers:** the dormant reservoir (717 men with tickets intact,
  never expires — consider attempt expiry after a gap); ~20% of drawn runners
  don't start (interacts with refund policy); the real fix for creep is a cap
  on inflow (qualifier / applicant cap).
- **Site security:** `getOfficialDrawing?…&withRunners=true` is public and
  returns runner profile fields the UI marks private (gender identity,
  birthdate, pronouns, emails, photo URLs). Caleb should have the developer
  restrict it. Nothing from those fields is in this repo.

### Context

Caleb (RD) emailed a proposal for "lotto 2.0" for the 2027 race (lottery moving
to Dec 2026). His points, paraphrased:

1. Lottery creep — reduce time-to-entry, especially for men. Wants base 4
   instead of base 2 (`4^n`), "average applicant in ~3 years or less".
2. Service (volunteer/trailwork) barely matters for multi-year applicants under
   the `ln` term; wants it indexed to years in the lottery; wants volunteering
   to be cumulative rather than one-year-only; keep trailwork.
3. Non-binary applicants: separate pool with 4 guaranteed spots, or proportional
   floor within a chosen binary pool.
4. Temper the previous-finish boost so it isn't "accidental elitism".
5. Looser refund/reset rules (50% / 25% / 0% windows; tickets reset only if you
   start, miss trailwork deadline, or don't register).
6. Proposed structure: `Tickets = 4^n + n(k + v + t)`.
7. Wants simulations with 6 years of data and +30%/yr growth.

Formula used for 2026 (confirmed from the export): `2^(n + k + 1) + 2·ln(v + t + 1)`.

### Data added: `2026HLdata.csv`

- Source: admin CSV export `applications-2026-high-lonesome-100-5.csv` (no
  gender/pool column) joined by `runner_id` to the public entrants API
  (`https://lottery.highlonesome100.com/lottery/lottery-api/listEntrants?lottery_id=2026-high-lonesome-100`),
  which carries `pool`, `total_tickets`, `odds`, `runner_id`. All 1,256 entrants
  matched; tickets agree 100%. The 40 unmatched CSV rows are `Denied`.
- Columns: `Lottery Pool`, names, `Age`, `Previous_Applications`,
  `Weighted_Finishes` (0/.5/1/1.5 — the export doesn't carry a raw finish count),
  `Extra_Trailwork_Points`, `Volunteer_Points`, `Tickets`, `System_Odds`,
  `Status` (drawn / waitlist / lost / preselect / denied), `Selection_Position`,
  `Pre_Selection_Reason`, `runner_id`.
- Draw structure: 125 per pool (incl. pre-selects: 29 M, 11 F) + 125-deep
  waitlist per pool. Lottery picks were therefore **96 M / 114 F**.
- The site stores `gender`, `birthGender`, `pronouns` privately and a public
  `gender_pool`; non-binary runners choose their pool. NB counts would need an
  admin export.

**2026 pool (lottery entrants, excl. pre-selects):**

| | Men | Women |
|---|---|---|
| Entrants | 906 | 310 |
| Lottery picks | 96 | 114 |
| Overall odds | 10.6% | 36.8% |
| Prior apps 0/1/2/3/4 | 567 / 208 / 99 / 27 / 5 | 265 / 42 / 3 / 0 / 0 |
| Any finish | 80 | 30 |
| Any service points | 97 | 51 |

Observed men's draw rate by prior apps 5.8 / 14.9 / 24.2 / 22 / 40% vs
formula-predicted 7.1 / 13.6 / 24.7 / 42 / 69% — consistent with noise (n=3
cohort was unlucky, 6 of 27 vs ~11 expected). The software does what we think.

**History (men in lottery):** 305 (2022) → 387 → 572 → 715 → 935 (2026).
Rookies: 234 → 286 → 396 → 452 → 567, ≈ +25%/yr. Women rookies similar rate.

**Retention (losers who re-applied next year, name-matched):** men ≈ 40–45%
after a first loss, ≈ 50–55% after later losses; women ≈ 25–30%. Count-based
estimates are a bit higher (~50/65%); name matching misses some people.

### Bug fix: `calc_lottery_odds()` in `app.R`

The "exact" odds function multiplied by survival twice (the pick probability
already contained the survival factor, then survival was updated with it
again). Odds summed to 88 instead of 96 on the 2026 men's pool; a 4-time
applicant showed 53% vs true 68%. This is why Monte Carlo and "exact"
disagreed. Fixed to

```r
survivors <- survivors * (1 - tickets / total_tix)   # each draw
odds <- 1 - survivors
```

Verified: sums to `n_picks`, matches 100k-draw Monte Carlo to ±0.0035, and
reproduces the site's published `System_Odds` to 1e-5 (the site uses the same
recursion, with 108 picks — presumably computed before final pre-selects).
Note this is still a mean-field approximation; fine for pools this size, off
by a few points on tiny toy pools. Monte Carlo remains ground truth.

Fast Monte Carlo trick used in the sim (equivalent to sequential weighted
sampling without replacement): `order(rexp(N) / tickets)[1:n_picks]`.

### Static counterfactuals on the 2026 men's pool (96 picks)

Per-person odds by prior applications:

| Formula | n=0 | n=1 | n=2 | n=3 | n=4 | rookie slots |
|---|---|---|---|---|---|---|
| current | 5.9% | 10.9% | 19.4% | 32% | 52% | 36 |
| `3^(n+k)` | 3.4% | 9.9% | 24.5% | 48% | 77% | 21 |
| `4^(n+k)` | 2.2% | 8.4% | 26.3% | 57% | 87% | 13 |
| Caleb `4^n + n(k+v+t)` | 2.1% | 8.5% | 26.8% | 59% | 86% | 13 |

- Caleb's additive booster is numerically a no-op (identical to `4^(n+k)`),
  and is zero at n=0 — so trailwork does nothing for rookies. Putting service in
  the exponent with a cap (`4^(n + k + min(0.5, (v+t)/4))`) makes a service
  point worth a fixed fraction of a year of waiting at every n.
- Finishes under base 4 with the current k schedule: a 3-finish rookie has
  13.7% vs 1.9% (7×). Flattening to "any finish = +0.5" gives 4% vs 2% (2×).
- Only 131 men at n≥2 already exceed a year's 96 slots.

### Cohort simulation: `cohort_sim.R` → `sim_results/`

Starts from 2026 entrants; 2026 losers re-apply w.p. retention at n+1; new
rookies bootstrapped from 2026 rookies growing 10/25/30%/yr; draw 96 M /
114 F; 6 formulas; 30 reps; 2027–2034. `Rscript cohort_sim.R` ≈ 3 min,
~220 MB. Base graphics only (no ggplot2 dependency).

**Men, cumulative P(in) for a rookie who never gives up, 25% growth:**

| First applies 2027 | yr1 | yr2 | yr3 | yr4 | yr5 |
|---|---|---|---|---|---|
| current | 5% | 12% | 22% | 35% | 50% |
| base 3 | 3% | 10% | 24% | 46% | 75% |
| base 4 | 2% | 8% | 24% | 55% | 89% |

| First applies 2030 | yr1 | yr2 | yr3 | yr4 | yr5 |
|---|---|---|---|---|---|
| current | 2% | 6% | 11% | 17% | 27% |
| base 3 | 1% | 4% | 10% | 21% | 40% |
| base 4 | 1% | 3% | 9% | 23% | 51% |

Key conclusions:

- The formula decides *who* waits, not *how much* waiting there is. 96 men/yr
  get in regardless. A steeper base turns the lottery into an orderly queue;
  it does not shorten the queue, and the queue grows with the pool.
- Base 4 does not achieve "in by 3 years" even for the 2027 cohort (24%); for
  the 2030 cohort it's 9% by year 3.
- Base 3 vs 4 are indistinguishable through year 3; they differ in year 4–5
  and in rookie slots (base 4: ~13 → ~6 by 2033; base 3: ~21 → ~11; current ~35).
- Realised: ~15–16% of the 2027 male rookie cohort ever runs within 8 years,
  under every formula, because most give up. That's throughput.
- Growth is the dominant variable (base 4, 2027 cohort by year 4: 66% at 10%
  growth vs 53% at 30%). The qualifier / pool-cap conversation is the real lever.
- Women's pool: ~37–40% odds every year; formula choice is nearly irrelevant.
- Refund leniency = higher retention = longer queue; and the
  "register-then-refund to keep tickets" loophole is more tempting when a
  year-3 ticket is 64× a rookie's rather than 8×.

Recommendation as of now: base 3 or 4 with finishes flattened (+0.5 for any
finish) and service in the exponent with a cap; lead the reply with the
throughput point and the 2030-cohort table.

### Automatic-entry rule ("in on your 3rd/4th try")

Added `auto_at` to `simulate_lottery()`: applicants with n >= auto_at are placed
before the draw; if they outnumber the slots they all get in and nobody else is
drawn. Results in `sim_results/men_auto_rule.csv` (men, 96 slots, lottery
among the rest with the current formula).

- **3rd try (n>=2):** infeasible immediately — ~150 automatics in 2027 vs 96
  slots (131 men are already at n>=2 in 2026). Once oversubscribed, nobody else
  is ever drawn and the tier snowballs (>500% of slots by 2034 at 25% growth).
- **4th try (n>=3), today's retention:** ~55% of slots in 2027, crosses 75%
  around 2030, exceeds 100% in 2031 (25–30% growth) or 2032 (10% growth).
- **4th try, guarantee-aware retention** (losers one short of the guarantee
  re-apply at 85% instead of 55%): ~80% of slots from 2027, >100% by 2029
  regardless of growth.
- Framing: an automatic rule is the exponent formula with base → infinity. It
  gives clarity but no control once the tier overflows, and it strengthens the
  retention feedback that lengthens the queue. A promise people can plan
  around needs a cap on inflow (qualifier / applicant cap), not a guarantee on
  outflow.

### Revision: dormant applicants (attempts need not be consecutive)

Garret confirmed prior attempts count even after skipping years. Data check:
71 of 348 men at n>=1 in 2026 (20%) skipped 2025. From dormancy ~18% return
the next year, ~11% the year after. Added to the sim: losers who don't
re-apply go dormant with n+1 retained and return w.p. `comeback`
(default c(.18, .11, .08)); `load_dormant_2026()` seeds the real reservoir
(559 men: 355 dormant 1 yr, 204 dormant 2 yrs; 122 already at n>=2).
**The tables above are superseded by these** (all men, 25% growth):

Persistent rookie, base 4: first applies 2027 → 2% / 6% / 16% / 35% / 64%
by years 1–5 (was 24% / 89% at yr 3 / 5). First applies 2030 → 0 / 1 / 4 / 9 / 20%.
Current formula, 2027 cohort → 5 / 11 / 18 / 28 / 39%.
Men's pool ≈ 1,160 (2027) → 1,980 (2029) → 2,550 (2030); n>=2 backlog > 500 by 2030.

Automatic entry, "4th try" (n>=3), share of 96 men's slots:
- today's retention: 63% (2027), 72% (2028), **~110% (2029)**, ~160% (2030) — nearly
  independent of growth rate in the first 3 years.
- guarantee-aware (85% re-apply when one short): 85% (2027), ~100% (2028), ~165% (2029).
- "3rd try": 170%+ from 2027, never recovers.

New lever for Caleb: expire prior attempts after a gap (e.g. skip two years →
reset). The dormant reservoir is the largest source of creep besides rookie
growth and it never decays under current rules.

### Revision 2: exact longitudinal panel from the site (`lottery_panel.csv`)

The site publishes every year's entrants and official drawing:
`listEntrants?lottery_id=<year>-high-lonesome-100` and
`getOfficialDrawing?lottery_id=…&withRunners=true`. Built `lottery_panel.csv`
(4,782 applications, 2,978 runners, 2020–2026) keyed by `runner_id`, with
status (drawn / waitlist / lost / preselect), position, tickets, odds, whether
the person actually ran that year (from HL100 results), and panel-derived
prior apps (matches the system's `Previous_Applications` for 97% of 2026).
Only non-sensitive fields kept. Note for Caleb / the developer: the
`withRunners=true` endpoint returns runner profile fields the UI marks as
private; those were not copied.

Exact facts (2022–2025), now the sim defaults:
- Picks per year (M/F): 2022 62/66, 2023 63/68, 2024 77/85, 2025 95/103, 2026 125/125 (incl. pre-selects).
- Waitlist call-ups who ran: ~20 M / ~28 F per year. ~20–23% of drawn runners don't run.
  Effective throughput ≈ drawn + call-ups → sim `picks = c(M = 118, F = 142)`.
- Retention (loser re-applies next year): M .42/.54/.57 at n=0/1/2; F .34/.50. Stable by year.
- Comeback from dormancy: M .22 (after 1 yr away), .10 (after 2); F .12.
- Dormant reservoir into 2027: **717 men** (324/193/112/88 by years away; n = 1/2/3/4: 559/116/34/8), 164 women.
- Past winners re-apply next year at 28%.
- Panel-derived retention supersedes the name-matched numbers above.

Results (men, supersede earlier tables):

Persistent rookie, cumulative P(in), 25% growth:

| | yr1 | yr2 | yr3 | yr4 | yr5 |
|---|---|---|---|---|---|
| current, first applies 2027 | 6% | 14% | 23% | 35% | 49% |
| base 3, 2027 | 3% | 11% | 23% | 43% | 68% |
| base 4, 2027 | 2% | 9% | 23% | 49% | 80% |
| current, 2030 | 2% | 5% | 9% | 15% | 22% |
| base 4, 2030 | 1% | 2% | 6% | 15% | 32% |

Men's pool ≈ 1,130 (2027) → 1,940 (2029) → 2,490 (2030). Realised: ~23% of
the 2027 rookie cohort runs within 8 years (any formula).

Automatic entry "4th try" (n>=3), share of 118 effective men's slots:
- today's retention: 49% (2027), 55% (2028), ~80% (2029), **~120% (2030)**, ~165% (2031).
- guarantee-aware (85%): 67% (2027), 75% (2028), **~115% (2029)**, ~175% (2030).
- "3rd try": ~138% from 2027 — infeasible.

### Open items

- Confirm with Caleb: is 125/pool the new race size or an over-draw?
- NB applicant counts — needs admin export of `gender` / `gender_pool`.
- Sim extensions not yet in the default run: `service_mode = "cumulative"`,
  women's tables (`summarise_years(sim, "F")`), pool cap / qualifier scenarios,
  returning-finisher modelling (currently implicit via rookie bootstrap).
- Port the exponential-race draw into the app's Monte Carlo.
- Environment: R was upgraded to 4.6 but the user package library is 4.5;
  `shiny`, `ggplot2`, `DT`, `bslib` etc. do not load until reinstalled.
