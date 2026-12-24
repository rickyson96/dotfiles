---
name: generate-readme
description: Deep-investigate a codebase and generate a comprehensive GitHub-friendly README.md. Use this skill when the user asks to "generate readme", "create readme", "write a readme", "document this project in markdown", or wants a comprehensive Markdown overview of a repository. Also trigger when the user says /generate-readme.
---

# Generate README

Generate a comprehensive, GitHub-friendly `README.md` for any codebase. The README explains the project's architecture, implementation, and key systems in **explanatory narrative prose** — not terse reference tables or bullet-point dumps.

## Process

1. **Investigate** — Launch parallel agents to deeply explore the codebase
2. **Plan** — Decide which sections are relevant based on findings
3. **Generate** — Build the README.md using the structure guide below
4. **Refine** — Re-read the output and actively fix issues

---

## Step 1: Investigate the Codebase

Speed matters here — launch **4–6 parallel exploration agents** to cover the codebase from different angles. Before launching, detect the project stack by reading the package manager manifest (package.json, pyproject.toml, go.mod, Cargo.toml, foundry.toml, etc.) so you can tailor agent prompts.

### Agent Prompts (adapt to the project)

**Agent 1 — Overview & Architecture:**
Read the package manifest, README, CLAUDE.md, and main entry point. Identify the framework, key dependencies, project purpose, and high-level architecture. Look for architecture docs or diagrams. Also check for `.env.example`, `docker-compose.yml`, `Makefile`, and `Taskfile.yml` to understand the dev workflow. Run `git log --oneline -20` to get recent project context.

**Agent 2 — Core Business Logic:**
Explore the main source directories (services/, models/, lib/, core/, src/). Understand the primary domain logic, key abstractions, data flow patterns, and how the pieces connect. For monorepos, identify each package/workspace and its role.

**Agent 3 — API / Routes / CLI:**
Explore API routes, controllers, handlers, middleware, or CLI command definitions. Map the endpoint structure, auth patterns, and request flows. Check for OpenAPI/Swagger specs, GraphQL schemas, or proto files.

**Agent 4 — Data & Infrastructure:**
Investigate database schema, migrations, ORM config, CI/CD pipelines (Jenkinsfile, GitHub Actions, Dockerfile), configuration loading, environment variables, background jobs, queues, and cron tasks.

**Agent 5 — Testing, UI & Integrations:**
Explore test structure and frameworks, frontend pages and components (if any), third-party service integrations, monitoring, logging, and metrics. For UI projects: identify screenshots, demo GIFs, or Storybook setup. Check for `CONTRIBUTING.md`, `CODE_OF_CONDUCT.md`, and `LICENSE`.

Skip agents that don't apply. A CLI tool doesn't need an API routes agent. A backend service doesn't need a UI agent. A library doesn't need a CI/CD agent. Use your judgment.

---

## Step 2: Plan Sections

Based on investigation results, decide which sections to include in the README.

### Length Target

Aim for a README that is **thorough but scannable**. Typical targets:
- Small library/tool: 200–400 lines
- Medium service: 400–700 lines
- Large application/monorepo: 700–1000 lines

If a section would exceed ~100 lines, split it into subsections or link to a dedicated doc file instead of inlining everything.

### Always include:
- Header (project name, one-line description, badges)
- Table of Contents (for READMEs with 5+ sections)
- Overview (what it does and why it exists)
- Quick Start (the fastest path from clone to running — 5 steps max)
- Architecture (high-level system design)
- Project Structure (annotated file tree)

### Include if the project has them:
- Tech Stack (when there are enough interesting dependencies)
- Key Concepts (domain-specific terms and abstractions)
- Core Components / Contracts / Services (detailed breakdown)
- Key Flows / Lifecycle (main processes or data flows)
- API Reference (REST/GraphQL/gRPC endpoints)
- Database / Schema (models, migrations, access patterns)
- Configuration (env vars, config files)
- Testing (strategy, frameworks, running tests)
- Deployment / CI/CD (pipeline, Docker, deploy process)
- Security Considerations (access control, trust model, known risks)
- Contributing (code style, PR process)

### Handling Existing READMEs

If a README already exists:
1. Read it fully before generating
2. **Preserve** any human-written content that adds value beyond what you can generate (decision rationale, historical context, team-specific notes, links to external docs)
3. Ask the user: replace, merge (keep valuable existing content and enhance), or write to `README_GENERATED.md`

Order sections so earlier ones provide context for later ones. Architecture before implementation details. Core flows before supporting infrastructure.

---

## Step 3: Generate the README

### Output Location

Write the complete file to `README.md` in the project root.

### Formatting Rules

Use standard GitHub-Flavored Markdown (GFM). GitHub renders this natively — no hosting needed.

**Header block:**
```markdown
# Project Name

> One-line description of what the project does.

[![Built with X](badge-url)](link) [![License](badge-url)](link)
```

Use shields.io badges where appropriate. Common badges: language/framework, license, CI status, coverage, latest version/tag.

**Table of Contents** (for READMEs with 5+ sections):
```markdown
## Table of Contents

- [Overview](#overview)
- [Quick Start](#quick-start)
- [Architecture](#architecture)
- [Project Structure](#project-structure)
- ...
```

Keep the TOC flat (no nested items) unless the README is very large.

**Section headings:** Use `##` for top-level sections, `###` for subsections, `####` for sub-subsections.

**Code blocks:** Use fenced code blocks with language tags:
````markdown
```go
func (s *Service) AddTransaction(ctx context.Context, req *models.Transaction) error
```
````

**File trees:** Use a fenced code block (no language tag, or `text`):
````markdown
```text
pkg/
├── connector/                # Provider integration layer
│   ├── adapter/              # Provider-specific adapters
│   └── client/               # Provider HTTP clients
├── transaction/              # Transaction processing service
├── paymentsession/           # Payment session management
└── models/                   # Domain models
```
````

**Flow diagrams:** Generate diagrams as hand-drawn SVG files and embed them as images. Do NOT use Mermaid code blocks — they render poorly on GitHub.

For each diagram needed:
1. Create an SVG file in `docs/diagrams/` (e.g., `docs/diagrams/architecture.svg`, `docs/diagrams/payment-flow.svg`)
2. Write the SVG directly using `<svg>`, `<rect>`, `<text>`, `<line>`, `<path>`, `<marker>` elements
3. Use a clean, professional style: rounded rectangles for nodes, arrows with markers for connections, clear labels, and a light color palette
4. Embed in the README as an image:

```markdown
![Architecture Overview](docs/diagrams/architecture.svg)
```

**SVG diagram style guidelines:**
- Use `font-family="system-ui, -apple-system, sans-serif"` for text
- Node fill colors: use soft pastels (e.g., `#e3f2fd` for blue, `#f3e5f5` for purple, `#e8f5e9` for green, `#fff3e0` for orange, `#fce4ec` for red)
- Node stroke: `#90caf9`, `#ce93d8`, `#a5d6a7`, etc. (matching but darker)
- Arrow stroke: `#616161` with `stroke-width="1.5"` and arrowhead markers
- Text: `font-size="13"` for labels, `font-size="11"` for sublabels, `fill="#333"`
- Rounded rectangles: `rx="8"` for nodes
- Group related nodes with a light background rectangle (`fill="#fafafa"`, `stroke="#e0e0e0"`, dashed)
- Keep diagrams compact — aim for 600-900px wide, proportional height
- Add a `viewBox` attribute for responsive scaling
- For sequence diagrams: use vertical lifelines with horizontal arrows between them

**Tables:** Standard GFM tables:
```markdown
| Column | Description |
|--------|-------------|
| value  | explanation |
```

**Callouts:** Use GitHub's blockquote alert syntax:
```markdown
> [!NOTE]
> Useful information.

> [!WARNING]
> Critical information.

> [!IMPORTANT]
> Key information.
```

**Links:** Use relative links for internal files: `[Transaction Service](pkg/transaction/service.go)`.

**Screenshots & Demos** (for UI projects):
```markdown
### Demo

![Screenshot description](docs/screenshots/main-view.png)
```

If the project has a UI but no screenshots exist, add a placeholder:
```markdown
> [!NOTE]
> Add screenshots here: `docs/screenshots/`
```

### Content Writing Guidelines

The most important thing: **write like you're explaining the project to a smart new team member**, not generating API reference docs. Every section should help the reader build a mental model of *why* things work the way they do.

**For each section:**
1. Open with a paragraph explaining the purpose and context — why does this part of the system exist?
2. Add detailed subsections with narrative explanations
3. Use tables and code blocks as *supporting material*, not as the primary content
4. Use callouts for important warnings, gotchas, or non-obvious behavior
5. Connect to other sections ("this is consumed by the handler described in [Key Flows](#key-flows)")

**What to avoid:**
- Sections that are just a table with no surrounding explanation
- Bullet-point-only sections with no narrative context
- Repeating information already in another section
- Generic descriptions that could apply to any project ("this service handles business logic")
- Overly verbose sections — if you're padding, cut it

**What to aim for:**
- Concrete references to actual file paths, function names, and class names
- Explanations of non-obvious design decisions and tradeoffs
- Descriptions of how data flows between components
- "Why" before "what" — motivation before mechanics
- Links to source files: `[ConnectorService](pkg/connector/service.go)`

### Section Templates

**Header:**
```markdown
# Project Name

> One-sentence description.

[badges here]

---
```

**Quick Start:**
```markdown
## Quick Start

```bash
# Clone and install
git clone <repo-url> && cd project-name
make install  # or npm install, etc.

# Configure
cp .env.example .env  # edit as needed

# Run
make run  # or npm start, etc.
```

> [!NOTE]
> See [Getting Started](#getting-started) for detailed setup instructions.
```

The Quick Start should be **5 steps or fewer** from clone to running. Link to a more detailed section for full setup instructions.

**Overview:**
```markdown
## Overview

[2-3 paragraph explanation of what the project is, what problem it solves, and who it's for.]
```

**Architecture:**
```markdown
## Architecture

[Paragraph explaining the high-level design.]

![Architecture Overview](docs/diagrams/architecture.svg)

[Paragraph explaining the key design decisions and tradeoffs.]
```

Generate the SVG file at `docs/diagrams/architecture.svg` with nodes for each major component and arrows showing data flow. Use grouped/labeled subgraphs for logical boundaries (e.g., "External", "Service Layer", "Internal Services").

**Project Structure:**
```markdown
## Project Structure

```text
root/
├── src/           # explanation
├── test/          # explanation
└── config         # explanation
```

[Brief explanation of the organization principle.]
```

For **monorepos**, show the top-level packages first, then detail each:
```markdown
## Project Structure

This is a monorepo managed by [tool]. Each package has a specific responsibility:

```text
packages/
├── api/           # REST API server
├── core/          # Shared business logic
├── web/           # React frontend
└── workers/       # Background job processors
```

### `packages/api`
[Brief description and key files]

### `packages/core`
[Brief description and key files]
```

**Getting Started:**
```markdown
## Getting Started

### Prerequisites

- Tool 1 (version)
- Tool 2 (version)

### Installation

```bash
command here
```

### Running Tests

```bash
command here
```

### Building

```bash
command here
```
```

**Footer:**
```markdown
---

<sub>Generated from codebase analysis. See source code for the most up-to-date details.</sub>
```

---

## Step 4: Refine

After generating, **actively re-read the README and fix issues**. Do not just check a list — actually read the output as a new team member would.

### Validation (read the file back and verify):
- All internal links (`#section-name`) resolve correctly — GitHub auto-generates anchor IDs from headings by lowercasing, replacing spaces with hyphens, and stripping special characters
- File tree renders correctly inside a fenced code block
- SVG diagrams exist at the paths referenced in `![](docs/diagrams/...)` image tags and render correctly (valid SVG with proper viewBox, no broken elements)
- No sections are terse/listy — rewrite any that are
- Cross-references between sections are accurate
- Code blocks have correct language tags
- Tables are properly aligned
- Relative file links point to files that actually exist (grep/glob to verify)

### Quality checks (fix if any fail):
- **The 30-second test:** Can a reader understand what this project does within 30 seconds of opening the README? If not, rewrite the header and overview.
- **The "so what" test:** Does every section explain *why*, not just *what*? If a section reads like a list of facts, add context.
- **The length test:** Is any section longer than ~100 lines? If so, split it or link to a separate doc.
- **The freshness test:** Does the README reference actual file paths that exist? Verify a sample of file links.
- **The self-contained test:** The README should be self-contained — a reader shouldn't need to open any other file to understand the project at a high level.

---

## Large Codebases

For large projects where generating everything at once would be unwieldy, break the generation into chunks:
1. Generate the top sections (header, quick start, overview, architecture, structure)
2. Add remaining sections in batches of 2–3, using Edit to append
3. Each chunk should be self-contained enough to write in one edit

This avoids context pressure from trying to hold the entire README in a single generation pass.


```markdown
grep -v
```
