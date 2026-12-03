---
name: drive-implementation
description: "Drive the implementation of a request."
disable-model-invocation: true
---

You have been provided the description of something to build.

The goal is to drive the entire development of the feature.

Every **child agent** below is either a subagent or a Rex child:

- **Subagent** (the Agent tool, run in the background): the default.
- **Rex child** (an interactive `claude` you orchestrate with Rex): only when
  the child works in a different working directory from yours (another
  repository or a worktree), or is long-lived and needs two-way communication
  with you. Call the Skill tool with `rex` before your first Rex command.

Communication to and from child agents should be sparse. Communicate primarily
through **context pointers**: to the spec, tickets, research notes, and previous
commits. Don't duplicate information already available via pointers.

### Workspace

- Each invocation of this skill uses your own Rex session (`$REX_SESSION`),
  renamed after the feature. Rex can't move panes between sessions, so don't
  create a new one. Do this before launching the first child; this skill is
  the user's request to rename the session and add tabs.
- Your own pane stays in its current tab. Each repository a Rex child works in
  gets its own tab in the session, named after the repository. Rex children
  working in a repository appear as panes in that repository's tab.
- Always start Rex children inside this session, never in a new one.

### Scope

The **scope** is the goal in the description and the code the work branch must
change to reach it. You guard it: every change on the work branch traces back
to the goal.

- Children keep their diffs within scope. Anything they notice outside it
  (pre-existing bugs, refactors, cleanups of neighbouring code) they report as a
  **follow-up** instead of changing it.
- Before accepting a child's commits, read their diff and send back any hunk
  that doesn't trace to its task.
- Follow-ups go in the report for the user to decide on.

### Child agents

- Each task names its scope, the skill to call, and where to write long
  output.
- After launching children, end your turn and wait for their reports. Then
  read the actual result (notes file, commits) before acting on a report.

#### Rex children

- Start each Rex child as a pane in its repository's tab without taking focus,
  labelled after its role (e.g. `explore`, `baseline`, `impl-<slug>`, `verify`), running
  `claude` with its first task as the prompt.
- Launch each child in the repository it works in, so it picks up that
  repository's `AGENTS.md`, skills, hooks and settings.
- Its task permits it to start subagents and asks it to report back when done
  or stuck by sending a one-line message to your pane (`$REX_SESSION` and
  `$REX_BLOCK`) with the `rex` skill.
- Capture a Rex child's pane if it has gone quiet.

### Steps

1. Review the description you've been given. The description should include:
   1. A clear idea of what the end goal is.
   2. All resources needed (e.g., designs, specs etc.) to achieve the goal.
   3. Clear instructions on how to validate the change.
2. (optional) Launch an `explore` child agent to conduct any exploration
   required by the ticket - relevant codebase files or external
   documentation. It saves markdown notes in a directory outside the repo,
   accessible by all future child agents. This lets implementer child agents
   focus on implementation rather than exploration.
3. If the work fixes a visual or behaviour bug and the issue has no
   screenshots or video of it, launch a `baseline` child agent. Before any
   change is made, it reproduces the bug and captures "before" evidence to the
   notes directory, following [Verification evidence](#verification-evidence).
   If it can't reproduce the bug, stop and ask the user.
4. Create a work branch (`alexj/<slug>`) if not already on a suitable branch.
5. Launch `impl-<slug>` child agents to implement the work:
   - A lone implementer runs in the work branch's checkout.
   - Parallel implementers each get their own worktree off the work branch:
     `git worktree add ~/src/plex/worktrees/<repo>/<slug> -b alexj/<slug> <work-branch>`,
     used as their working directory. Once all are finished, integrate their
     commits onto the work branch and remove the worktrees.
   - Each implementer calls the Skill tool with `tdd` to build the ticket, and
     commits its work before reporting done.
6. Once all implementers are finished, call the Skill tool with `code-review` on
   the work branch. Triage each finding against the [scope](#scope):
   - **In scope**: a defect the work branch introduces, or part of the goal it
     misses.
   - **Follow-up**: everything else, including pre-existing issues, refactors,
     and style preferences.

   Fix the in-scope findings in a single `impl-fixes` child agent, listing them
   one by one as its whole task.
7. Once code review is complete, launch a `verify` child agent. It validates the
   work using the pre-agreed verification steps and saves its evidence and a
   `verification.md` to the notes directory, following
   [Verification evidence](#verification-evidence). If baseline evidence
   exists, it reads it first and repeats each check with the same kind of
   capture, steps and starting state.
8. If the `verify` child agent flags any issues, triage them as in step 6, then
   go back to step 5 and address the in-scope ones with an implementer child
   agent.
9. When verification has finished, the working tree should be clean with all
   work committed. Close every Rex child pane and repository tab you started. Write
   `report.html` to the notes directory and `open` it. It covers:
   1. Relevant implementation notes.
   2. Anything that has diverged from what was originally scoped.
   3. Anything for the user to action or decide, including every follow-up.
   4. Verification evidence, with screenshots and videos referenced by relative
      path. Embed videos with `<video controls>` and their key-moment
      screenshot as the poster. Show before/after pairs side by side.
   5. The branch, commits, and pointers to the spec and tickets.

   Call the Skill tool with `artifact-design` first and follow its page
   contract, so the page can be published unchanged. Don't publish it unless
   the user asks. Notify the user with a short summary and the file path.

### Verification evidence

`baseline` and `verify` child agents collect evidence for the final report,
read by a developer reviewing the work.

- `verification.md` lists each check with its result (pass/fail), its evidence
  files by relative path, and a one-line caption per file.
- Screenshots for static visual state: layout, styling, a single screen.
- Video for anything that happens over time: flows, sequences of actions,
  animations, transitions, loading states, focus movement, scrolling. Each
  video also gets a screenshot of its key moment.
- Before/after only for fixes; "before" comes from the issue's media or the
  `baseline` child. New work gets "after" only.
- For non-visual changes, record the command and its trimmed output, e.g. an
  example API request and response.
- Capture failures as carefully as passes.
- Any tool will do, as long as the output plays in a web page and a GitHub PR
  (`.png`, `.mp4`, `.gif`). One flow per clip, trimmed to the action, under
  10 MB.

### Decisions

When a decision for the user turns on something visual (layouts, screenshots,
perf numbers), write `decision-<slug>.html` to the notes directory the same way
and `open` it, then ask in the terminal.

### Style

- Squash code review and verification fix commits into the main commits for the feature.
