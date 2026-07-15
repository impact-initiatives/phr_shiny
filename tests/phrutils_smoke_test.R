# ============================================================
# phrutils — Smoke Test / Review Script
# Exercises every exported function with a plausible valid call
# (and, where relevant, an invalid call under soft=TRUE) and
# reports PASS / FAIL / ERROR per function.
# ============================================================

library(phrutils)

results <- list()

.check <- function(name, expr) {
  res <- tryCatch(list(status = "OK", value = expr), error = function(e) {
    list(status = "ERROR", value = conditionMessage(e))
  })
  results[[length(results) + 1]] <<- data.frame(
    fn = name, status = res$status,
    detail = paste(utils::capture.output(print(res$value)), collapse = " "),
    stringsAsFactors = FALSE
  )
  invisible(res)
}

df  <- data.frame(id = 1:5, value = c("a","b","a","c",NA), num = c(1,2,3,NA,5),
                   start = as.Date("2024-01-01") + 0:4,
                   end   = as.Date("2024-01-01") + 5:9,
                   stringsAsFactors = FALSE)
ref_df <- data.frame(id = 1:5)

# ---- Error handling ----------------------------------------------------
.check("phr_message",  phr_message("test message"))
.check("phr_warning",  withCallingHandlers(phr_warning("test warning", origin = "smoketest"),
                                            warning = function(w) invokeRestart("muffleWarning")))
.check("phr_error (expect throw)", tryCatch(phr_error("boom", origin = "smoketest"),
                                             error = function(e) paste("caught:", conditionMessage(e))))
.check("phr_assert TRUE",  phr_assert(TRUE, "should not fire"))
.check("phr_assert FALSE (expect throw)", tryCatch(phr_assert(FALSE, "should fire"),
                                                     error = function(e) paste("caught:", conditionMessage(e))))
.check("phr_failed(NULL)", phr_failed(NULL))
.check("phr_failed(list())", phr_failed(list()))

# phr_try()/phr_try_step() return a structured list with $success — check
# via phr_failed(), don't expect the raw expression value.
res_try_ok <- phr_try({1 + 1}, on_error = "return", step = "add")
.check("phr_try success -> not failed", !phr_failed(res_try_ok))
res_try_err <- phr_try({stop("boom")}, on_error = "return", step = "fail-case")
.check("phr_try error -> failed()==TRUE", phr_failed(res_try_err))

res_step_ok <- phr_try_step({1 + 1}, step = "add")
.check("phr_try_step success -> not failed", !phr_failed(res_step_ok))
res_step_err <- phr_try_step({stop("boom")}, step = "fail-case")
.check("phr_try_step error -> failed()==TRUE", phr_failed(res_step_err))

# ---- Type / date helpers -------------------------------------------------
.check("ensure_value NULL->default", ensure_value(NULL, "default"))
.check("ensure_value passthrough",   ensure_value("x", "default"))
.check("phr_convert_date",     phr_convert_date("2024-01-15"))
.check("phr_convert_datetime", phr_convert_datetime("2024-01-15 10:30:00"))
.check("phr_infer_column_type numeric", phr_infer_column_type(c(1,2,3)))
.check("phr_infer_column_type char",    phr_infer_column_type(c("a","b")))
.check("phr_parse_hhmm", phr_parse_hhmm("14:30"))

# ---- Validation (soft = TRUE unless noted) --------------------------------
.check("phr_validate_dataframe ok",  phr_validate_dataframe(df, soft = TRUE))
.check("phr_validate_dataframe bad", phr_validate_dataframe("not a df", soft = TRUE))
.check("phr_validate_columns ok",    phr_validate_columns(df, c("id","value"), soft = TRUE))
.check("phr_validate_columns bad",   phr_validate_columns(df, c("nope"), soft = TRUE))
.check("phr_validate_column_types",  phr_validate_column_types(df, list(id = "numeric"), soft = TRUE))
.check("phr_validate_numeric ok",    phr_validate_numeric(df$num, soft = TRUE))
.check("phr_validate_numeric bad",   phr_validate_numeric(df$value, soft = TRUE))
.check("phr_validate_character ok",  phr_validate_character(df$value, soft = TRUE))
.check("phr_validate_logical",       phr_validate_logical(c(TRUE, FALSE), soft = TRUE))
.check("phr_validate_factor",        phr_validate_factor(factor(df$value), soft = TRUE))
.check("phr_validate_date",          phr_validate_date(df$start, soft = TRUE))
.check("phr_validate_datetime",      phr_validate_datetime(as.POSIXct("2024-01-01 10:00:00"), soft = TRUE))
.check("phr_validate_list",          phr_validate_list(list(1,2), soft = TRUE))
.check("phr_validate_choice ok",     phr_validate_choice("a", c("a","b"), soft = TRUE))
.check("phr_validate_choice bad",    phr_validate_choice("z", c("a","b"), soft = TRUE))
.check("phr_validate_range",         phr_validate_range(df, "num", min = 0, max = 10, soft = TRUE))
.check("phr_validate_pattern",       phr_validate_pattern(df, "value", "^[a-z]+$", soft = TRUE))
.check("phr_validate_no_missing",    phr_validate_no_missing(df, c("num"), soft = TRUE))
.check("phr_validate_non_negative",  phr_validate_non_negative(df, c("num"), soft = TRUE))
.check("phr_validate_unique ok",     phr_validate_unique(df, c("id"), soft = TRUE))
.check("phr_validate_unique bad",    phr_validate_unique(df, c("value"), soft = TRUE))
.check("phr_validate_no_duplicates", phr_validate_no_duplicates(df, soft = TRUE))
.check("phr_validate_no_constant_columns", phr_validate_no_constant_columns(df, soft = TRUE))
.check("phr_validate_mutually_exclusive",  phr_validate_mutually_exclusive(df, c("id","num"), soft = TRUE))
.check("phr_validate_dependency",    phr_validate_dependency(df, "id", "num", soft = TRUE))
.check("phr_validate_date_order",    phr_validate_date_order(df, "start", "end", soft = TRUE))
.check("phr_validate_date_order_vectors", phr_validate_date_order_vectors(df$start, df$end, soft = TRUE))
.check("phr_validate_join_keys",     phr_validate_join_keys(df, ref_df, "id", soft = TRUE))
.check("phr_validate_reference_values", phr_validate_reference_values(df, "value", c("a","b","c"), soft = TRUE))
.check("phr_validate_schema",        phr_validate_schema(df, list(id = "numeric", value = "character"), soft = TRUE))
.check("phr_validate_not_null ok",   phr_validate_not_null(1, soft = TRUE))
.check("phr_validate_not_null bad",  phr_validate_not_null(NULL, soft = TRUE))
.check("phr_validate_vector_length", phr_validate_vector_length(1:5, min_length = 1, soft = TRUE))
.check("phr_validate_all_character", phr_validate_all_character(c("a","b"), soft = TRUE))
.check("phr_validate_all_date",      phr_validate_all_date(as.Date(c("2024-01-01","2024-01-02")), soft = TRUE))
.check("phr_validate_all_factor",    phr_validate_all_factor(factor(c("a","b")), soft = TRUE))
.check("phr_validate_all_logical",   phr_validate_all_logical(c(TRUE,FALSE), soft = TRUE))
.check("phr_validate_all_numeric",   phr_validate_all_numeric(c(1,2,3), soft = TRUE))

# ---- Colors ----------------------------------------------------------
.check("get_color_palette reach1", get_color_palette("reach1", n = 5))
.check("get_color_palette water",  get_color_palette("water", n = 5))
.check("group_colors",         group_colors(n = 3))
.check("hygiene_colors",       hygiene_colors(n = 3))
.check("ipc_colors",           ipc_colors(n = 5))
.check("iycf_area_colors",     iycf_area_colors())
.check("reach_colors",         reach_colors(ramp = 1, n = 5))
.check("sanitation_colors",    sanitation_colors(n = 3))
.check("sex_colors",           sex_colors())
.check("traffic_light_colors", traffic_light_colors(n = 3))
.check("water_colors",         water_colors(n = 3))

# ---- Report ------------------------------------------------------------
final <- do.call(rbind, results)
cat("\n============================================================\n")
cat(sprintf("TOTAL: %d   OK: %d   ERROR: %d\n",
            nrow(final), sum(final$status == "OK"), sum(final$status == "ERROR")))
cat("============================================================\n\n")
print(final, row.names = FALSE)

errs <- final[final$status == "ERROR", ]
if (nrow(errs) > 0) {
  cat("\n---- ERRORS ----\n")
  for (i in seq_len(nrow(errs))) cat(sprintf("  %-35s %s\n", errs$fn[i], errs$detail[i]))
}
