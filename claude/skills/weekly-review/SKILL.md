---
name: weekly-review
description: Run the user's weekly review with them -- prepare a decision sheet, walk the Weekly review checklist in Tickler.org, apply the outcomes in org. Use when the user says "weekly review" or "time for the review", or when the Weekly review entry is due.
---

# Weekly review

The checklist is the body of the `Weekly review` entry in `Tickler.org`
(see the org skill's file map). It is the one home for which steps exist and
their order; this skill covers the agent's part in each. Every org change
goes through the org skill: its baseline check, edit mechanics and commits.

Ground rules:

- The user decides; the agent prepares and applies. A review is for
  decisions. Work an item turns up (research, a fix, a reply) becomes a
  scheduled TODO unless the user chooses to do it now.
- The user's own pass is a required step, not an optional one. After the
  sheet and the agenda views, stop and wait while they review inboxes,
  tasks and projects themselves. Commit their edits as their own commit
  before continuing.
- Present every list grouped by context; see the org skill's contexts rule.
- Captures arrive mid-review. Handle each with the org skill, then return
  to the step in progress.

## Before the user starts: the pre-read sheet

An experiment since 2026-12: the review used to take the user most of a
day, much of it spent reading. Do the mechanical reading first, read-only
(a background agent suits it), and hand over one sheet of decisions:

- Every PR or issue linked from an open TODO or WAIT: its state via `gh`.
  Merged or closed means propose closing the entry; a WAIT whose blockers
  have all landed is over.
- WAITs older than two weeks: the last activity on what they wait for.
- Overdue SCHEDULED items, and DEADLINEs in the next seven days.
- Stuck projects (no open child), and projects whose children are all done.
- Duplicate clusters (the org skill's Duplicate sweep).
- Pointers (`Part of PROJ ...`, `Area: ...`) naming a project or area that
  was renamed or closed.

One line per finding: `file:line`, what was found, the proposed action. The
user answers; apply in batches.

## Step notes

- **Clear IN.** For each `Inbox.org` and `phone-inbox.org` entry, look for
  an existing home first (grep), then propose one. Email: process the inbox
  the Gmail connector reaches (propose a capture per thread; archive once
  the user agrees). The user clears their other inboxes by hand: hand off,
  and expect captures to arrive while they work.
- **Duplicate sweep.** Start it in the background while the user clears
  inboxes.
- **Reschedule.** List overdue and today's items; propose a spread over the
  week that keeps today light and respects deadlines. Repeaters: rescheduling
  a `++` item moves the whole series; a `.+` item's next date is computed from
  when it is marked done.
- **Agenda views.** Render a custom view (`U`, `z`, `R`, ... from
  `org-agenda-custom-commands`) as text through emacsclient:

      (let ((org-agenda-sticky nil)
            (org-agenda-window-setup 'current-window))
        (save-window-excursion
          (org-agenda nil "R")
          (prog1 (buffer-substring-no-properties (point-min) (point-max))
            (org-agenda-quit))))

  After the views, stop for the user's own pass.
- **Areas.** For each area, find open entries naming it (`Area: X`; the
  name may wrap across lines) and entries that belong by topic without
  naming it. Raise the areas with nothing open; the user decides whether
  one needs a project.
- **Maybe.** Archive every `:cold:` entry (`org-archive-subtree`, outermost
  cold entries only): cold means skipped, so let it go. Then the user skims
  the warm ones; what they skip gets `:cold:`.
- **Close.** Commit, then mark the `Weekly review` entry DONE.

## Closing: time per client

Review work on a client's items is billable to that client. Estimate the
time per context from the session's commit timestamps (the time since the
previous commit goes to that commit's context), give ranges, and name what
the commits can't show: time before the session, and the user's own pass.
The user logs it.

Not yet designed: contract-specific reviews, where each client's slice runs
on that client's time. Raise it if the user wants to try.
