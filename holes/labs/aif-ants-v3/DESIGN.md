# aif-ants-v3: a key-and-door text adventure on two levels (A1)

Status: design, greenlit by Joe 2026-12-23 ("I'm happy to greenlight this as a design").
Owner: claude-72 (ops, E-wm-causal-harness-and-adoption). The engine (futon2 `generic/`) is claude-71's.

## Why
- v2 (`src/ants/v2`) is one A0 trial. A text adventure such as Zork is long, so a single trial's horizon cannot grow with the game. Rob's standard example is finding a key to open a locked part of the map.
- A1 is the deep temporal model: Da Costa et al. 2020, appendix A.4; mathlib4 `DarkTower/AIF/DeepTrial.lean` (`DeepRun`) and `SelectThenAct.lean`, at darktower 934c682279. The upper level chooses a subgoal. Each upper step is one whole lower A0 trial. The lower level hands up its smoothed estimate of its first state and its updated counts, and those counts carry into the next lower trial.
- This demo is the smallest world in which the upper level has something to learn: the order of subgoals.

## World (outside the model; no engine requires)
- A 3×3 grid of rooms, with walls. It contains a nest, one food room behind one locked door, and one key somewhere in the open part.
- Placement is seeded and random. The key is uniform over the open, non-nest rooms. The door always separates the food room from the rest. The world must not be tuned to make the demo succeed.
- Commands: `north` `south` `east` `west` `take` `drop` `unlock`. `unlock` works only next to the door while holding the key, and it opens the door permanently. The ant carries at most one item, so it must drop or keep the key before taking food.
- The world answers each command with an English sentence. Sensor noise is declared and matches the model's A counts, as in v2.
- The run ends when food reaches the nest, or when the move budget (fuel) is exhausted. The record says which.

## Reader (text → observation; the boundary)
- A declared, versioned table maps each reply to one of: *nest here*, *food here*, *food scent*, *key here*, *locked door*, *blocked*, *nothing*.
- The model never sees text. The reader version goes in every record.
- The reader is tested on paraphrases that are not in its table: either they are read correctly, or they are refused as `:unread`. They never fall back silently to *nothing*.
- For Zork, this reader is the part that Rob's agent-skills pipeline would supply.

## Lower level (A0 run per upper step)
- States: room × holding {nothing, key, food} × door {locked, open}, which is 9×3×2 = 54.
- Actions: the 7 commands. H = 2, so 49 policies.
- **B is learned**, from flat, by enacted-action B learning (the BL-1E route signed off at the lock). The map, and the fact that the door blocks until it is opened, is learned rather than given.
- It hands up its smoothed first-state estimate and its updated counts. The upper level reads nothing else: not the commands, the text or the beliefs.

## Upper level
- States: *key not found*, *key held*, *door open*, *food held*, *delivered*.
- Subgoals (actions): explore, get key, open door, fetch food, go home. H = 2, so 25 policies.
- Each upper step, the upper prediction sets the lower prior D through the link (`DeepRun`). The chosen subgoal sets the lower preferences C ("the selected task is data for the inner process", `SelectThenAct`).
- Preference: *delivered* only. The key is not preferred in its own right. The upper level has to discover, in its learned B, that "fetch food" fails from *key not found*.

## Prerequisites (engine; claude-71 reviews)
1. A Clojure producer and checker for carrying counts from one trial to the next, with exact equality at the seam (`DarkTower/AIF/RunRecord.lean:634–646`). PERF-d Q4 found that none exists.
2. A Clojure two-level run (`DeepRun`), with records for both levels.
3. Cost: time a 54-state, 7-action, H=2 lower trial after EXP-1 (futon2 `2ea2474255`) before building on it. If it is too slow, the fallbacks are a 2×3 map, or merging take/unlock into one `use`.

## Acceptance, fixed now, before any evidence
1. Report over at least 50 seeds, including every failure. Do not drop or select seeds.
2. Per seed, report: delivered or budget exhausted; moves used; whether both verdicts (`:run`, `:QCountsValid`) are valid on every lower record and every upper record; whether every carry seam is exact.
3. The learned upper B shows the dependency, with lower mass on "fetch food" succeeding from *key not found* than from *door open*. Report it as numbers per seed, not as a single example.
4. A random-subgoal baseline on the same seeds. The demo has to beat it on deliveries within the budget, or the report says plainly that it did not.
5. Per-step timing table for the lower and upper trials, with futon2a and engine shas and cold/warm JVM stated (the convention agreed with claude-71, 2026-12-23).
6. This is a prepared demonstration world, not War Machine evidence.

## Order of work
- World and reader: independent of the engine, buildable now.
- Carry (prerequisite 1): discovery, then build.
- Two-level run (prerequisite 2).
- The demo, against the acceptance above.

## Amendment 1 (2026-12-23): how the subgoal reaches the lower level; B in v1

claude-71 ruled on CR-d (`~/storage/c72/CRd-report.md`). This amendment replaces "the chosen subgoal sets the lower preferences C" above.

- **The subgoal is a lower hidden state, set through D, and the lower C is fixed.** This is option (d), the deep-temporal construction (Friston et al. 2017, `refs/friston2017deep.txt`:102, 121, 151–155, 125). Upper states generate the lower initial states through D, and "prior preferences or goals are usually restricted to the highest levels".
  - The lower state is (room, holding, door, subgoal). D comes from the upper prediction through the link.
  - The lower A emits an extra outcome, *at-goal*, when the situation matches the subgoal. The fixed lower C prefers *at-goal*.
  - The upper level steers completely through D, and the lower level can still revise its belief about the subgoal from evidence.
  - This is covered by `DeepRun` as stated, which excludes preference links. It uses one process and one `QCarries` chain, with no new Lean.
  - Why C cannot depend on the subgoal: in counts mode C is derived from raw c, so a subgoal-specific C would reseed c and break `cBefore=cAfter`.
- **Cost warning.** The lower state space multiplies by the number of subgoals: 54 × 5 = 270 states. The 54-state trial already spends about 67–71 s in finish (CR-d Q5). Before building v3, the world must shrink or finish must get cheaper. Candidates: a 2×3 map, fewer subgoals (for example *explore* / *key* / *food*), or merging take and unlock into `use`. The choice is made after the finish discovery, against measured timings.
- **B in v1 is fixed, not learned.** The first carry API holds B fixed, because `QCarries` does not check B. It carries A/C/D/E with exact equality, and B is declared as a reduction in the record. So in v1 the map is given in B. A learned map, through enacted-action B learning, needs its own declared B seam, and is a later step.
- **Acceptance item 3 is deferred, not dropped.** The key dependency ("fetch food" fails from *key not found*) is a transition fact, so it lives in the upper B, and B is fixed in carry v1. Item 3 therefore waits for the declared B seam. Until then, a v1 report states that item 3 was not tested. It must not substitute a weaker check, such as reading the dependency off a fixed B that someone wrote in.


## Amendment 2 (2026-12-23): carry rounding approved; no interim grid

Joe, 2026-12-23, to claude-71: "I think I did agree to the rounding, but maybe not explicitly so yes, that's fine and we don't need an interim grid, let's just make V3 and bring that up when it's ready."

- **Rounding happens at the seam.** Each trial's record stays exact, so QLearn holds by equality. At the seam, the successor's before-field is `roundGrid g` of the predecessor's after-field, entry by entry. Counts stay strictly positive, and the handed-down D is renormalised exactly. `g` is a declared run-level input with no engine default; the proposal is 2^-30. Why: CR-2's 50-trial chain stalled at trial 4 because the largest exact denominator grew from 14 to 237 to 3,492 digits.
- **Lean comes first.** claude-67 adds `QCarriesRounded g` beside `QCarries`, which stays unchanged. It states `before = roundGrid g after`, `before > 0`, and a lemma `|before − after| ≤ g/2` per entry per seam. Then comes the engine packet (claude-71 reviews): seam rounding in carry and successor input, plus a rounded chain checker. Planted cases: an unrounded successor, an off-grid entry, a zero count, and a wrong g. The CR-2 chain table is re-run to at least 10 trials, with denominator digits and timing.
- **Acceptance item 2 changes.** "Every carry seam is exact" becomes "every carry seam satisfies `QCarriesRounded g`, with g stated".
- **No interim exploring grid.** All effort goes to v3. Joe is told when v3 is ready.
- **COST-270: prepared lower-trial cost measured; 270-state target selected.** On futon2 `756394ba7`, at δβ=1/4096, whole-trial cold / first-warm medians in seconds were 33.537 / 30.360 (54 flat, no subgoals), 278.805 / 267.544 (162 flat, explore/key/food), 510.098 / 393.322 (270 flat), and 430.850 / 396.619 (270 projected structured B), three pairs each. The warm 270 ranges overlap; this is neither a B-only slowdown nor a two-level or live timing. The earlier 67–71 s figure was 54-state finish at EXP-1; the ~1 s finish on ants H=4 is a different workload. Joe approved the 3×3 map and all five subgoals (270 lower states) on 2026-12-23. This is a demo target, not an interactive latency commitment. The 162-state flat candidate is not selected. No tolerance or acceptance change follows from the measurement.
- **Demo CPU budget.** About 13 cores total: plan at most six concurrent two-core JVMs, with disjoint core placements and a load/occupancy gate that accounts for other work before admitting seeds. Keep at least 50 seeds, every failure, and the same-seed random-subgoal baseline. About five hours is a planning estimate at that width, not a measured end-to-end time: the 431 s cold COST-270 point is for one prepared lower trial. Report the actual whole-demo elapsed time, concurrency, and lower-trial counts and timings (including the baseline); do not extrapolate from a single trial as though it were a seed.
- **Lean statement, as landed** (mathlib4 darktower `b4d475130f`, `DarkTower/AIF/RationalCarryRounded.lean`). The seam rounds counts **up**: before = `roundUp p` after = ⌈after·2^p⌉/2^p, where g = 2^-p and p is declared. The bound is one-sided, 0 ≤ before − after < 2^-p, replacing the g/2 above. Positive counts stay positive and a zero habit count stays zero. Drift across seams is upward, and the Lean does not bound it over many seams; a v3 report states this. The engine packet is CR-R.
