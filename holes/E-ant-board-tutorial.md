# E-ant-board-tutorial — the board as a tutorial on the AIF variables

Joe, 2027-01-01: the board at /wip/ants/board shows only which policy won per G.
He wants each ant's turn to show the variable settings, so the board teaches the
variables, and a feature grid of the supplement's per-variable status chips.

Finding (claude-4, 2027-01-01): each checked move's record already carries obs,
belief, A–E, W, F, G, risk, ambiguity, novelty, policyPrior, posterior, beta and
the learning counts before and after. `ants.worker.board-feed/worker-row` keeps
only G and posterior per policy. No engine work is needed.

Packets (Kimi, dispatched and reviewed by claude-4):
1. Feed: `worker-row` carries per-turn variable values keyed by the supplement's
   variable ids, plus count changes since the ant's previous round.
2. Board panel: per-turn variable table, one sentence naming the term that
   decided the choice, links to the supplement cards. Depends on 1.
3. Supplement (futon2 `scripts/wm_aif_variables_page.py`): the Ant, live tab
   embeds the board, stale password sentence removed, a feature grid of
   variables × {A0, A1, L1, L2, L3} status chips with column counts.

Revision (Joe, 2027-01-01, after 1 and 3 were dispatched): no iframe. Mount the
board itself in the supplement so that interactions with the ants act on the
variables. So:
2'. Board panel (as 2) and make the board mountable: `board_live.cljs` exports a
   mount function taking a root element and a base URL ("ants/"); element lookups
   are scoped to the root, the fetch uses the base, CSS is scoped to a board
   class. On selecting an ant or a round it dispatches a DOM CustomEvent
   (`ants:turn`, detail = that ant's :variables, round, name); clicking a
   variable name dispatches `ants:variable` (detail = variable id). board.html
   calls the same mount, so there is one build, served by the ants service.
4. Supplement: the Ant, live tab loads `ants/board.js` and `ants/board.css` from
   the same origin and mounts the board inline. `ants:variable` opens the card;
   `ants:turn` writes the selected ant's value for this turn into each
   variable's A0 cell and grid cell, and marks the rows that turn used. The
   iframe change from packet 3 is replaced here.

Live data: the board feed reads the running seed's records, all six ants every
round. Nothing prepared.

## Status (claude-4, 2027-01-01 17:50 UTC)
Published and checked live in headless Chromium: the supplement's Ant, live tab
mounts the board inline; selecting a turn fills each variable's A0 cell and the
grid's This-turn column; clicking a variable on the board opens its card beside
the board (wide screens). Commits: futon2a 7ac43af b3ff3df 7a3da06 4ffca13
(release 4ffca13b3d83); futon2 67580404f 79497940e f1d457d40 ecfea4fc2 and the
split-view fix. Open: /wip/ants/ is served without gzip (~29 KB per round).
