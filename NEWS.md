# phrshiny news

## phrshiny 0.0.0.9000 (development)

### New
* Reporting module: `mod_phr_reporting_ui()` / `mod_phr_reporting_server()`
  offer the documents in a `phr::Report` object's `..document_registry` in an
  actions panel (dropdown + "Generate Document", which calls the object's
  `generate_quarto_doc()`). The Report object is app-defined and stored in the
  session with `PHRSession$set_report()` (module id `"report"`, saved with the
  project); see `phr_report_registry()`, `phr_report_choices()` and
  `phr_report_generate()`.
* `phr_sample_size_config()` (with `phr_default_site_methods()`,
  `phr_default_hh_methods()`, `phr_default_site_method_designs()`): the sample
  size module now takes one `config=` (replacing `calculators=`) that sets the
  calculators offered, the site/cluster and household method options, the
  design each site method implies, and the pre-selected calculations.
* Settings > Context Settings: `mod_phr_context_settings_server()` modal (menu
  item id `context_settings_btn`, registered by `phr_shell_server()`) with three
  tabs: Demographics (expected population demographics, overall or per stratum;
  `phr_get/set_demographics()`), Livelihoods (the former "Customize
  Livelihoods" editor, still opened by `customize_livelihoods_btn`) and WASH
  (improved/unimproved water and sanitation classification;
  `phr_get/set_wash_mapping()`). Stored with the project via
  `PHRSession$get/set_context_setting()`. The livelihoods editor is now
  registered whether or not `livelihoods` is configured.
* Livelihoods mapping editor: `mod_phr_livelihoods_server()` (modal opened from
  the `customize_livelihoods_btn` menu item, registered by `phr_shell_server()`
  when `livelihoods` is configured). The mapping now has columns
  `dataset, variable, value, category` (`phr_livelihoods_normalize()`; the legacy
  `strategy` column is accepted) and is stored in a private `PHRSession` field
  (`get_livelihoods_mapping()` / `set_livelihoods_mapping()`), saved with projects.
  `phr_shell_server()` gains `lang_r`.
* `mod_phr_analysis_quant_ui()` / `mod_phr_analysis_quant_server()` moved from
  iphraApp; the session object is now `phr_session` (was `iphra_session`).
* Shared styling moved from iphraApp: `base`, `layout`, `components`, `modules`,
  `shell` CSS and the Inter fonts now ship with phrshiny. Colour tokens are now
  semantic: `--phr-primary*` (was coral), `--phr-secondary*` (was teal),
  `--phr-body` (charcoal), `--phr-heading` (ink), `--phr-surface` (ivory), plus
  `--phr-status-*`. `phr_use_assets(theme =, vars =)` loads an app stylesheet
  after phrshiny's and injects token overrides. Template:
  `inst/templates/app-theme-template.css`.
* Moved from iphraApp: `phr_has_protocol_tool()`, `phr_get_indicator_bank()`
  (new `protocol_module` argument) and the livelihoods mapping accessors
  `phr_{default,get,set,reset}_livelihoods_mapping()` and
  `phr_livelihoods_category_choices()`. The default mapping and categories are
  supplied by the app through `phr_configure_session(livelihoods = )`
  (`app_context()$livelihoods`).
* `phr_check_api()`: start-up check that dependency packages export what the
  app uses; requirements come from `app_context()`.
* `phr_project_files_server()`: save/open project observers moved from
  iphraApp; apps supply `file_ext` / `file_version` from their `app_context()`.
* Pluggable sample-size calculators: `phr_sample_calculator()`,
  `phr_default_sample_calculators()`, `phr_calc_panel()`, `phr_calc_result()`,
  and `mod_phr_planning_sample_size_*()`.
* `phr_planning_complete_rv()` workflow helper.
* Translations are split per package; phrshiny registers its own file on load
  (`phr_translations_register("phrshiny")`).
* `inst/templates/app_context_template.R`: starting point for new apps.

### Fixes
* Tool pickers no longer crash at start-up with "Tool object of class <list>
  has no set() method" (`phr_is_tool()` guard in `phr_save_tool_field()`).

### Internal
* One function per file under `R/`; classes in `class_*.R`; modules keep UI and
  server together; constants in `constants.R`; package-level imports in
  `phrshiny-package.R`.

Breaking changes to exported names or signatures must be listed here, and
deprecated first with `lifecycle::deprecate_warn()`.
