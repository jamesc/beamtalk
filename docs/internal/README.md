# Internal Documentation

Internal notes for people working on the Beamtalk compiler and runtime. They are
not for end users.

Each file has one verdict, checked against the code in BT-6063:

- **current**: read against the code and still right.
- **updated**: was out of date and has been brought in line with the code.
- **historical**: a record of its date. It has a banner at the top that names
  what superseded it. Do not rewrite it, and do not rely on it for how the code
  works today.

## Architecture and design

| Document | What it covers | Verdict |
|----------|----------------|---------|
| [Semantic Analysis](semantic-analysis.md) | The passes `analyse_full` runs, what it returns, the type checker's place, and the hand-off to lowering and codegen | current (rewritten by BT-6043, paths re-checked) |
| [Type System Design](type-system-design.md) | Type system approach, `InferredType`, generics, protocols, narrowing | updated (status line, `InferredType` and `TypeProvenance` shapes) |
| [Set-Theoretic Types: North Star](set-theoretic-types-north-star.md) | Directional vision that ADR 0102 stays compatible with | current (vision, makes no claims about code) |
| [Positioning](positioning.md) | Where Beamtalk sits among BEAM languages | current (strategy, makes no claims about code) |
| [Parser Architecture](parser-architecture.md) | BT-109 parser research spike | historical |
| [Design: Self-as-Object](design-self-as-object.md) | BT-151 design of `Self` and reflection | historical (ADRs 0005, 0006) |

## Runtime and protocols

| Document | What it covers | Verdict |
|----------|----------------|---------|
| [REPL Internals](repl-internals.md) | Workspace pieces, sessions, evaluation, edit executor, request jobs | updated (rewritten: no compiler daemon; ADR 0157 locking and request handling) |
| [Internal Protocols](beamtalk-protocols.md) | REPL wire protocol pointer, compiler port, actor messages | updated (rewritten: compiler port, ADR 0156 cell, ADR 0157 jobs) |
| [Class-Keyed ETS Tables Investigation](class-keyed-ets-tables-investigation.md) | BT-2222 survey of the class-keyed tables | historical (ADR 0158) |

## Implementation tracking

| Document | What it covers | Verdict |
|----------|----------------|---------|
| [Operator Implementation Status](operator-implementation-status.md) | Documented versus implemented binary operators | updated (file paths and line numbers) |
| [Coverage Analysis](coverage-analysis.md) | Core Erlang compile-test coverage | historical (ADR 0159) |
| [Gap Analysis](beamtalk-gap-analysis.md) | Codebase against the DDD model | historical (ADR 0117) |

## Spike findings and research

Validation work run ahead of an ADR's implementation phases. Each records what
held, what broke, and what the next phase had to change.

| Document | What it covers | Verdict |
|----------|----------------|---------|
| [ADR 0105 Phase 0](adr-0105-phase0-spike-findings.md) | BT-2776: live image re-checking | historical (ADR 0105) |
| [ADR 0115 Phase 1](adr-0115-phase1-spike-findings.md) | BT-3216: xref receiver-type key | historical (ADR 0115) |
| [Test Overlap Report](test-overlap-report.md) | BT-6068: tests covering the same behaviour at more than one layer | current (measured 2026-12-12) |
| [Test Overlap Report, generated](test-overlap-report-generated.md) | Tool output behind the report. Do not edit | current (generated 2026-12-12) |
| [December Fast-Path Measurement](fast-path-measurement-bt-6323.md) | BT-6323: did the instantiation, derived-cache, value-dispatch and tracing-flag fast paths pay for themselves; per-path verdicts with the commands | current (measured 2026-12-15, on `d0b594874`) |

## Audits

| Document | What it covers | Verdict |
|----------|----------------|---------|
| [Docs audit 2: development and internal](docs-audit-2/development-and-internal.md) | BT-6324: findings from checking `docs/development/` and `docs/internal/` against the code | historical (audited 2026-12-15) |

## When to add documents here

Add internal docs for:

- Design rationale for complex systems that is too long for an ADR.
- Compiler and runtime internals not exposed to users.
- Research and spike findings.

Put a verdict row in this README when you add a file. When a file stops matching
the code, update it or add the historical banner.

## Relationship to issues

Issues are discrete work items. These documents hold the wider context.
Reference an issue as `[BT-90](https://linear.app/beamtalk/issue/BT-90)`, or as `jamesc/beamtalk#90` if it is on GitHub.
