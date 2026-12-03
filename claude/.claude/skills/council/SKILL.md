---
name: council
description: Convene a council of independent advisors with distinct perspectives to deliberate on a decision, design, plan or question, then synthesise a verdict. Use when the user types /council, asks for a "council", "second opinions", "multiple perspectives", or wants a hard trade-off pressure-tested before committing.
---

# Council

Get independent, un-anchored opinions on a question, then synthesise one recommendation.

## 1. Frame the question

- Restate the question in one or two sentences, plus the decision to be made.
- Gather the context advisors need (relevant files, diffs, constraints, options already on the table). Pass paths, not dumps.
- Do not include your own leaning in the brief — advisors must not be anchored.

## 2. Pick the council

Default to these five; swap or add seats when the topic calls for it (e.g. Security, Accessibility, Product, Ops):

| Seat | Lens |
|---|---|
| Pragmatist | Simplest thing that ships safely now. Cost, effort, scope creep. |
| Architect | Long-term design, maintainability, coupling, consistency with existing patterns. |
| Sceptic | Attacks the premise and every option. Failure modes, edge cases, hidden assumptions. |
| User advocate | Impact on end users and teammates: UX, performance, clarity. |
| Outsider | Fresh eyes, no domain priors. Proposes an option nobody has mentioned. |

## 3. Convene (in parallel)

- **In Herdr (`HERDR_ENV=1`)**: load the `herdr` skill and start each advisor as its own agent pane, one prompt per seat. Wait for all to finish and read their output back.
- **Otherwise**: launch one `Agent` per seat in a single message so they run concurrently.

Each advisor prompt contains: the framed question, context pointers, its seat and lens, and this required output:

```
Position: <one-line recommendation>
Reasoning: <3-5 bullets>
Biggest risk: <one line>
Confidence: low | medium | high
```

Advisors are read-only: no edits, commits or outward-facing actions.

## 4. Synthesise

As chair, weigh the positions on merit, not by vote count. Report:

```
## Verdict
<recommendation in 1-2 sentences>

## Where the council agreed
- ...

## Where it split
- <seat>: <position> — <why it matters>

## Risks to watch
- ...
```

Keep it short. Mention a dissent only if it could change the decision. Do not act on the verdict unless the user asks.
