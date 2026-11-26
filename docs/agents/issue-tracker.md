# Local Markdown issue tracker

Keep each feature under `.scratch/<feature-slug>/`. Save the spec as `spec.md` and each implementation ticket as `issues/<NN>-<slug>.md`, starting at `01`. To publish, create the relevant file. To fetch a ticket, read its path or use its number within the feature.

Record triage state in a `Status:` line near the top of the ticket using the values in `triage-labels.md`. Append discussion under `## Comments`.

## Wayfinding

- Store the map at `.scratch/<effort>/map.md` with Notes, Decisions-so-far, and Fog sections.
- Store child tickets at `.scratch/<effort>/issues/NN-<slug>.md`. Record the question in the body and use `Type:` with `research`, `prototype`, `grilling`, or `task`.
- Record dependencies in a `Blocked by: NN, NN` line. A ticket is unblocked once every listed ticket is `resolved`.
- Pick the first open, unblocked, unclaimed ticket by number. Save `Status: claimed` before starting.
- To resolve a ticket, append `## Answer`, set `Status: resolved`, and add a brief summary and link to the map's Decisions-so-far section.
