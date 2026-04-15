# iphRa — Draft Coding Standards

Version: draft  
Last updated: 2025-12-07

Purpose
- Provide a concise, actionable set of coding and collaboration standards for the iphRa standalone offline Shiny application and its companion R package(s).
- Make code readable, maintainable, testable, and safe for development.

Scope
- Applies to all R code (package code, app code under inst/app, Shiny modules), tests, documentation (vignettes, README), and CI configuration in the iphRa repository.

Table of contents
1. General R style  
2. Project / package structure  
3. Shiny-specific patterns (+ req / validate / need explanation)  
4. Naming & API design  
5. Documentation & comments  
6. Testing  
7. Dependency & environment management (renv)  
8. CI  
9. Git, branching & PR workflow (including Copilot/agent branches)  
10. Security & secrets (local-app focused)  
11. Logging, telemetry & error handling (iphra_log)  
12. Performance & caching  
13. Use of AI / Copilot agents  
14. Linting & formatting tools  
15. Release & versioning  
16. Coding patterns & observe/observeEvent templates (iphra_try, iphra_try_step, iphra_warning, iphra_error)

1. General R style
- Follow the tidyverse style conventions as a baseline (Hadley Wickham).
- Indentation: 2 spaces. No tabs.
- Line length: wrap at 100 characters; prefer 80–100 for readability.
- Naming:
  - Functions & methods: snake_case (e.g., calculate_risk_score()).
  - Objects/variables: camelCase (e.g., patientData, riskThreshold).
  - S3/S4 generics: keep method names consistent with base R conventions but use snake_case for function names.
  - Constants: ALL_CAPS acceptable for global constants if needed (e.g., DEFAULT_THRESHOLD), but prefer well-named camelCase values scoped locally.
- Avoid deep nesting; prefer small helper functions (max ~200 lines; prefer <100).
- Prefer pure functions (no side effects) for core logic; side effects (writes to disk, saving files) must be explicit in names (e.g., save_report(), write_template()).
- Use explicit argument names in function calls where helpful; provide sensible defaults.

2. Project / package structure
- Top level:
  - DESCRIPTION, NAMESPACE, R/, man/, tests/, renv.lock, renv/activate.R, inst/app/ (Shiny app), resources/ (core technical info, reference tables, templates).
- R/:
  - Keep modules per file or grouped logically; expose a small public API via exports in NAMESPACE.
- inst/app/:
  - UI and server entrypoint(s), static assets (www/), modules in modular subfolders.
- resources/:
  - Store canonical reference tables, template files, CSVs for test/demo data, JSON/YAML policy files, and other technical artifacts that must be read by the package at runtime.
  - Access resources with system.file("resources", "filename", package = "iphRa") or a small resource helper (e.g., iphra_resource_path()).
- tests/:
  - testthat structure: tests/testthat/, tests/testthat.R, test fixtures in tests/fixtures or tests/data.
- docs/ or vignettes/: user guides, README, architecture diagrams.
- /ci/ or .github/workflows/: CI configuration and infra helper scripts.

3. Shiny-specific patterns
- Use Shiny modules for reusable UI/server components:
  - UI: patient_risk_module_ui(id, ...)
  - Server: patient_risk_module_server(id, ...)
- Keep business logic out of server functions; server should orchestrate reactive flows and call pure logic functions from R/.
- Avoid long reactive chains; prefer reactiveVal/reactiveValues for shared state and small observeEvent handlers.
- Use isolate() sparingly — prefer explicit triggers with eventReactive/observeEvent.
- Prefer returning ggplot objects from plotting functions; transform to renderPlot/renderPlotly in UI layer.
- Validation helpers in server:
  - Use req(), need(), and validate() to guard required inputs and provide clear, user-facing messages.
    - req(expr, message = NULL): short-circuits a reactive if expr is FALSE/NULL/empty; use when downstream code must not run without a required input. Example: req(input$file) prevents further code until a file is provided.
    - need(condition, message): returns a validation object used with validate(); use this when you want to show a custom validation message in the output area rather than silently stopping. Example within a render* block: validate(need(nrow(df) > 0, "No rows after filtering")).
    - validate(...): used inside render* expressions to display validation messages in the UI output area.
  - Practical guidance:
    - Use req() early in reactive expressions to short-circuit when essential inputs are missing.
    - Use need()/validate() in render* contexts to show user-friendly validation messages where the output would appear.
    - Do not use these functions as a substitute for robust error handling—they are for input validation and user feedback, not for catching unexpected runtime exceptions.

4. Naming & API design
- Public-facing functions (exported) should be small, well-documented, and stable.
- Keep function signatures explicit; avoid long ellipses (...) as primary input conduits.
- Use consistent parameter ordering: data, config, options.
- For modules, id is always the first parameter for server and UI functions.
- Examples:
  - calculate_risk_score(data, config = list(...))
  - patient_risk_module_ui(id, show_filters = TRUE)
  - patient_risk_module_server(id, data_source = NULL)

5. Documentation & comments
- Use roxygen2 for exported functions; all exported functions must have roxygen docs with @param, @return, @examples.
- Document assumptions, units, and edge cases in function headers.
- Keep inline comments short and focused; prefer self-documenting code where possible.
- Provide a README with quickstart steps to run the app locally, run tests, add dependencies, and run the resource loader.

6. Testing
- Unit tests:
  - Use testthat; place unit tests under tests/testthat/.
  - Aim for >80% coverage for core, business-critical code.
- Integration tests:
  - Use shinytest2 or testServer for UI module behaviors and reactive logic.
  - Because this is a self-contained offline app, prefer local fixtures and mocked inputs rather than external service calls.
- Test data:
  - Keep small deterministic fixtures under tests/fixtures/ or tests/data/; reference canonical fixtures in resources/ when shared.
  - Do not store production PII in test fixtures.
- CI should run tests on PRs and fail the build on test failures.

7. Dependency & environment management (renv)
- Always use renv for reproducible dependencies.
- Commit renv.lock and renv/activate.R to the repo; do not commit renv/library/.
- Use renv::install() to add new dependencies, then renv::snapshot(prompt = FALSE).
- In CI, run: Rscript -e 'install.packages("renv"); renv::restore()' before tests.

8. CI
- CI (PRs): run lintr, static checks, renv::restore(), unit tests, and basic integration checks.
- Keep secrets in CI secret storage only (GitHub Actions secrets, vault) — do not store in repo.
- Avoid automatic deploy steps for now. Deployment/CD will be added later when we are ready.

9. Git, branching & PR workflow
- Branch naming:
  - component/<componentName> — for development of an individual component (e.g., component/patientFilter).
  - feature/<shortDesc> — for larger features that may span multiple components.
  - fix/<issueNumber>-<shortDesc>
  - chore/<desc>
  - hotfix/<desc>
  - ui — a long-lived branch for aggregating UI-focused component merges.
  - server — a long-lived branch for aggregating server/back-end component merges.
- Branching strategy:
  - Develop each component in its own branch (component/<componentName>).
  - When a component is ready, merge component/<componentName> into either ui or server branch depending on which part of the app it affects.
  - The ui and server branches are integration branches; once a coordinated set of components is validated together, merge ui and server into main (or create a PR that targets main).
  - This lets multiple component-level feature branches progress in parallel and be integrated in a controlled way.
- Copilot / agent-created branches & PRs:
  - Agents (Copilot-style) must create branches with a clear prefix: agent/<agentName>/<feature>-<timestamp> (e.g., agent/shiny-scaffolder/patientRisk-20251207T1500).
  - Agent PRs should target a component branch if the change is for a specific component, or ui/server if the change is integration-level — prefer targeting the component branch so reviewers can review small focused changes.
  - Agents must not merge PRs; human review and approval are required.
- Commit messages:
  - Use the format: commit MMDDYYYY: short description  
    Example: commit 12072025: add patient risk filter module
  - Keep commit messages short and actionable; reference issue numbers where applicable.
- PRs:
  - Small, focused PRs preferred (ideally <400 LOC).
  - Provide a clear PR description: purpose, testing steps, screenshots if UI changes.
  - Require at least one code review approval and CI passing before merge.
  - Use squash-and-merge for feature/component branches; preserve changelog entries in the PR body if relevant.

10. Security & secrets (local-app focused)
- This app is self-contained and is not intended to connect to external databases at this stage; avoid adding external connection code unless explicitly authorized.
- Never hardcode credentials or tokens. Use environment variables and secret stores when external integration is added in the future.
- Sanitize any user input before rendering in HTML; validate inputs and escape as needed.
- Add a security checklist in PRs that touch connectors, auth, or new external integration code (if/when such features are introduced).

11. Logging, telemetry & error handling (iphra_log)
- Centralize logging via a small logging helper named iphra_log (wrapper around logger or a custom lightweight logger).
- iphra_log is a function that accepts (level, message, origin = NULL). Use it to record session-scoped or application-level logs.
- Log at appropriate levels: DEBUG, INFO, WARN, ERROR. Avoid logging PII.
- For user-facing errors, show clear messages and capture stacktrace/diagnostics in internal logs only.
- Example usage:
  - iphra_log("info", sprintf("Loading %s, rows = %d", patientDataName, nrow(patientData)), origin = "data_loader")
- Ensure telemetry does not capture PII. Keep telemetry optional and configurable via settings.

12. Performance & caching
- Cache expensive computations or local file reads using pins, memoise, or a local caching helper (e.g., iphra_cache).
  - Example: use pins::board_local("data/pins") or a small local cache helper for reproducible cached artifacts.
- Keep other performance considerations minimal for current stage; optimize when profiling indicates need.

13. Use of AI / Copilot agents
- Agents may be used for scaffold generation, PR templates, and developer automation.
- Agents must not commit secrets or merge PRs without explicit human approval.
- Every agent-run that changes code must create a PR with:
  - A clear summary of changes, list of files, and a test checklist.
  - A metadata comment indicating agent name, timestamp, and prompt used (for audit).
- Human reviewers must verify generated code for security, correctness, and style before merge.

14. Linting & formatting tools
- Use styler to format R code: add a pre-commit or CI step to enforce styling.
- Use lintr with a project-specific .lintr configuration (rules tuned to project).
- Optional: use pre-commit hooks for R (pre-commit, pre-commit-hooks).

15. Release & versioning
- Follow semantic versioning for package releases (MAJOR.MINOR.PATCH).
- Tag releases in Git and include changelog entries (CHANGELOG.md) for user-facing changes.
- Release checklist: tests passing in CI, renv.lock updated, docs built, and release notes drafted.

16. Coding patterns & observe/observeEvent templates (iphra_try, iphra_try_step, iphra_warning, iphra_error)
- Purpose: enforce consistent, robust error handling and observables structure across the app.
- Core helpers (interfaces present in utils_errors.R):
  - iphra_log(level, message, origin = NULL)
    - Writes a session-scoped or app-scoped log entry (see utils_errors.R for session-scoped store behavior).
  - iphra_try(expr, on_error = c("warn", "return", "abort"), origin = NULL, hint = NULL, step = NULL)
    - Safe try wrapper. On error, behaves according to on_error:
      - "warn": calls iphra_warning(...) and returns NULL invisibly
      - "abort": calls iphra_error(...) which short-circuits in Shiny (via req(FALSE)) or aborts outside Shiny
      - "return": returns a structured list(success = FALSE, error = ..., origin = ..., step = ..., hint = ...)
    - Supports nested context via origin and step; formats messages accordingly.
  - iphra_try_step(expr, step, hint = NULL)
    - Convenience wrapper that calls iphra_try(..., on_error = "return", step = step) for granular step-level error context.
  - iphra_warning(message, type = "Warning", origin = NULL, hint = NULL)
    - Emits a user-facing warning (Shiny notification or console) and records/logs it via iphra_log.
  - iphra_error(message, type = "Error", origin = NULL, hint = NULL)
    - Emits a Shiny-safe error (notification + local stop via req(FALSE)) or aborts outside Shiny; logs via iphra_log.
- Example observeEvent template using the actual helpers (match the implementation in utils_errors.R)
```r
observeEvent(input$run_analysis, {
  # 1) quick input validations (short-circuit if missing)
  req(input$run_analysis)
  req(!is.null(reactiveValues$data), cancelOutput = TRUE)

  # 2) run main logic wrapped in iphra_try so unexpected errors are captured
  res <- iphra_try({
    # Step 1: validation step (returns structured result on failure)
    validation_res <- iphra_try_step({
      # perform validation; stop() on validation failure
      if (is.null(input$param) || input$param == "") stop("Parameter must be provided")
      TRUE
    }, step = "Validation")
    if (isFALSE(validation_res$success)) return(validation_res)

    # Step 2: core logic - call pure functions; return computed result
    main_res <- iphra_try_step({
      computed <- compute_main_result(data = reactiveValues$data, params = input$param)
      computed
    }, step = "Core Logic")
    if (isFALSE(main_res$success)) return(main_res)

    # Step 3: post-processing / formatting for UI
    post_res <- iphra_try_step({
      formatted <- format_results(main_res)
      formatted
    }, step = "Post Processing")
    if (isFALSE(post_res$success)) return(post_res)

    # On success, return a list consumed by the caller
    list(success = TRUE, result = post_res)
  },
  on_error = "warn",
  origin = "Module: analysis",
  hint = "Check input parameters and data"
  )

  # 3) results handling
  if (isTRUE(is.list(res) && isTRUE(res$success))) {
    # render outputs using pure results
    output$analysis_plot <- renderPlot({
      res$result$plot
    })
    showNotification("Analysis completed.", type = "message")
    iphra_log("info", "Analysis completed successfully", origin = "Module: analysis")
  } else {
    # error case: iphra_try already logged and emitted appropriate notifications
    output$analysis_plot <- renderPlot(NULL)
    # Optionally show a concise message to the user (no stack traces)
    showNotification("An error occurred while running analysis — please check logs.", type = "error")
  }
})
```
- Guidelines:
  - Always validate inputs first (req/need/validate where suitable).
  - Wrap the observable/handler logic in iphra_try so unexpected errors are captured and handled consistently.
  - Use iphra_try_step for logical subsections to provide step-level context for easier debugging and aggregation.
  - Do not expose stack traces or internal diagnostics to end-users; show friendly messages and log details with iphra_log.
  - Keep side-effects explicit and minimal in server code; prefer returning pure results to the UI layer which then renders them.

Appendix — quick checklists
- New dependency:
  - renv::install("pkg")
  - renv::snapshot(prompt = FALSE)
  - commit renv.lock
- New Shiny module PR:
  - Code (ui/server) + tests (shinytest2/testServer) + docs/example + screenshot(s)
  - CI green, at least one reviewer
- Preparing for release:
  - renv::snapshot(), CI green, tests passing, changelog updated

Contact & governance
- Decisions about these standards and exceptions are handled via the repo's maintainers. Changes to this document should be proposed via PR with at least one maintainer reviewer.
