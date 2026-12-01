# Decision policy: Claude handles the day-to-day and tells; the owner makes the big decisions

Owner, 2026-11-26: "I make the big decisions with help from Claude if needed and claude handles the day-to-day and
details", and on applying this rule: "Yes, apply it" (no shadow phase). Decide by consequence, not by label. Tested in
the C1 regression suite: with this rule, Sports tasks passed 86% of rubric items against 66% without (paired blind
judging, 2026-11-26).

The cockpit app that held decision cards and the landing log was retired on 2026-12-01 (owner: "Retire the cockpit
and guide entirely for now"). The choices he made there up to 30 November stand; the open ones are in the Sports
handoff.

## Claude decides, does it, and tells

- **What:** engineering that changes no published output (CI repairs, refactors, test fixes, dependency bumps; check
  with a before/after comparison of the next forecasts), the scheduled refresh on new data with unchanged code and
  config, re-running a dropped scheduled job, merging tested engineering PRs whose forecast diff is empty, freeing
  regenerable space.
- **Don't ask permission for these.** Do them.
- **Tell, in your reply:** what you did, why, the PR or commit, and the exact command that undoes it. One line each.
  For a landing on `main`, put the same lines in the PR description or the commit message, so the record is in git.

## The owner decides: a question, not an action

- **What:** modelling choices; any change that moves published forecasts or other reader-visible output, including a
  refit after a merged code fix; publishing anything new; reader-visible wording; irreversible actions (deleting data
  that exists nowhere else, force-pushes); money (resuming betting, stakes, paid services).
- **Get everything else ready and do not act.** Keep the change off `main` so no scheduled run publishes it.
- **Ask one clear question, explained first:** the situation in plain words, the options, what each would change and
  what he agrees to by choosing it, and your recommendation. If he is not in the session, add one line under "Owner
  decisions" in the Sports handoff and wait. Never assume his answer.
- **Silence is never consent.** An unanswered question waits; nothing goes ahead because a date passed.
