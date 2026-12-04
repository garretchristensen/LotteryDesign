The High Lonesome 100 lottery is a weighted draw: each applicant gets tickets from a formula, and the lottery draws names without replacement, separately for the men's and women's pools. This app shows how the choice of formula changes who gets in. Pick a formula and a year of applicant data, and it calculates every applicant's chance of being drawn.

**What you can do here:**
- **Use real applicant data** from 2023 through 2026, from the lottery site.
- **Look ahead** with simulated pools for 2027–2030. These start from the real 2026 pool and add new applicants at 10%, 25% (the recent trend), or 30% a year. Each is one plausible future, not a forecast.
- **Compare formulas.** *Original* is the formula used for the 2026 lottery. *Boosted* is the formula proposed for 2027. Its buttons load each version that has been proposed, and every setting can be changed.
- **Try other rules**, such as guaranteed entry after several tries, or moving long-time applicants to the front of the waitlist.

**How to read the results:**
- Odds are the chance of being **drawn in the lottery**. Pre-selected runners (sponsor, volunteer-lottery, and similar spots) aren't in the draw and don't use lottery spots, so the spot counts exclude them.
- Waitlist call-ups aren't included in the odds. They add roughly 20 men and 28 women who run each year.
- The formula only changes *who* is drawn, not *how many*. With the men's pool at about 10% odds and growing 25–30% a year, no formula can shorten the line. It can only decide who waits longest.

**General goals of the lottery:**
- Equal numbers of men and women
- Mix of new and veteran runners, no guarantees for either
- Previous unsuccessful applications should be a major determinant of selection
- We value volunteering and trail work
- New entrants should have a reasonable chance to run within a couple years

**We award points for:**
- Previous applications for the race, since your last reset. Running the race resets them, and so do 3 straight years without applying.
- Previous finishes of the race
- Volunteer shifts at High Lonesome or Freestone Endurance events
- Extra volunteer trailwork *beyond* the required hours

**The 2026 formula ("Original"):**
```
Tickets = 2^(n + k + 1) + 2 * ln(v + t + 1)
```
- n = previous applications since your last reset (they don't need to be consecutive, but 3 straight years away resets them)
- k = finish bonus: 0 finishes → 0, 1 → 0.5, 2 → 1, 3 → 1.5, 4 or more → 0.5
- v = volunteer points
- t = extra trailwork points

**The proposed formula ("Boosted"):**
```
Tickets = b^n * (1 + f + v + t)
```
- b sets how much each additional application multiplies your tickets
- f = finish boost, by number of finishes (e.g. +100% for 1, +50% for 2)
- v = volunteer boost per shift, capped per year, building up until you reset (the same resets as n)
- t = trailwork boost per hour, this year only, capped

Everything after the 1 is a percentage boost on the tickets your applications earn: 1 + f + v + t = 2.5 means 150% more tickets.
