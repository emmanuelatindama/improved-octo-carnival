# -----------------------------------------------------------------------------
# Stability App - server
# -----------------------------------------------------------------------------

# Defensive load: if server.R is sourced without global.R, load helpers from R/.
if (!exists("read_input_data", mode = "function")) {
  app_dir <- tryCatch(
    dirname(normalizePath(sys.frame(1)$ofile)),
    error = function(e) getwd()
  )
  r_dir <- file.path(app_dir, "R")
  if (dir.exists(r_dir)) {
    for (f in sort(list.files(r_dir, pattern = "\\.R$", full.names = TRUE))) {
      source(f)
    }
  }
}

function(input, output, session) {

  # --- 1. Read CSV or Excel -------------------------------------------------
  raw_data <- reactive({
    req(input$file)
    tryCatch(
      read_input_data(input$file),
      error = function(e) validate(need(FALSE, conditionMessage(e)))
    )
  })

  # --- 2. Auto-detect time and batch columns --------------------------------
  time_col <- reactive({
    req(raw_data())
    detect_time_column(raw_data())
  })

  batch_col <- reactive({
    req(raw_data())
    detect_batch_column(raw_data())
  })

  # Every batch/lot candidate found, so the sidebar and Data Preview can say
  # which one was used when a file holds more than one.
  batch_candidates <- reactive({
    req(raw_data())
    batch_column_candidates(raw_data())
  })

  output$detected <- renderText({
    req(raw_data())
    build_detection_text(time_col(), batch_col(), batch_candidates())
  })

  # Warn when the batch column was chosen from several candidates.
  output$batch_column_note <- renderUI({
    req(raw_data())
    msg <- batch_column_warning(raw_data())
    if (is.null(msg)) return(NULL)
    div(
      style = "color: #b26a00; font-weight: bold; margin-bottom: 10px;",
      msg
    )
  })

  # Remaining columns = everything except time and batch.
  remaining_cols <- reactive({
    req(raw_data())
    remaining_columns(raw_data(), time_col(), batch_col())
  })

  # --- 3. Response variable(s) (from remaining columns) ---------------------
  # Several responses may be selected; every analysis runs once per response
  # and the results are reported in the order the responses were selected.
  output$response_ui <- renderUI({
    req(raw_data())
    selectInput(
      "response", "Response variable(s) (numeric):",
      choices = remaining_cols(), multiple = TRUE
    )
  })

  # Selected responses, de-duplicated, in selection order. The single source of
  # truth for "which attributes are we analysing" across the whole app.
  responses <- reactive({
    r <- input$response
    if (is.null(r)) return(character(0))
    r <- as.character(r)
    unique(r[!is.na(r) & nzchar(r)])
  })

  # Stable input-id suffix per response (spec inputs keep their values when the
  # selection changes order).
  response_ids <- reactive(response_input_ids(responses()))

  # --- 4. Optional non-poolability factors ----------------------------------
  output$nonpoolable_ui <- renderUI({
    req(raw_data())
    selectInput(
      "nonpoolable", "Non-poolability factor(s) (optional):",
      choices = setdiff(remaining_cols(), input$response),
      multiple = TRUE
    )
  })

  # --- 5. Optional poolability factors --------------------------------------
  output$poolable_ui <- renderUI({
    req(raw_data())
    selectInput(
      "poolable", "Poolability factor(s) (optional):",
      choices = setdiff(remaining_cols(), c(input$response, input$nonpoolable)),
      multiple = TRUE
    )
  })

  # Coerce types: time -> numeric, batch -> factor, selected factors -> factor,
  # response -> numeric (text or 0 -> NA).
  processed_data <- reactive({
    req(raw_data())
    preprocess_data(
      df = raw_data(),
      time_col = time_col(),
      batch_col = batch_col(),
      response_col = responses(),
      factor_cols = c(input$nonpoolable, input$poolable)
    )
  })

  # Warn when a response column produced missing values (one line per
  # selected response; silent for responses that coerced cleanly).
  output$response_warning <- renderUI({
    req(processed_data())
    resp <- responses()
    if (length(resp) == 0) return(NULL)
    msgs <- lapply(resp, function(r) {
      msg <- response_missing_message(processed_data(), r)
      if (is.null(msg)) return(NULL)
      div(msg)
    })
    msgs <- msgs[!vapply(msgs, is.null, logical(1))]
    if (length(msgs) == 0) return(NULL)
    div(
      style = "color: #b30000; font-weight: bold; margin-bottom: 10px;",
      msgs
    )
  })

  # Report batches with fewer than 3 distinct timepoints under the selected batch
  # configuration -- these are dropped from the stability analysis. Shown once a
  # response variable is chosen; reacts to the factor and batch-unit selections.
  # Reported per response, since which batches fall below 3 timepoints depends on
  # that response's own missing values.
  output$small_batches_note <- renderUI({
    req(raw_data())
    resp <- responses()
    if (length(resp) == 0) return(NULL)
    bc <- batch_col()
    tc <- time_col()
    if (is.null(bc) || is.null(tc)) return(NULL)
    bum <- if (is.null(input$batch_unit_mode)) "batch_only" else input$batch_unit_mode
    multi <- length(resp) > 1
    notes <- lapply(resp, function(r) {
      dropped <- small_batches_report(
        raw_data(), response_col = r, time_col = tc, batch_col = bc,
        poolable = input$poolable, nonpoolable = input$nonpoolable,
        batch_unit_mode = bum
      )
      prefix <- if (multi) paste0(r, ": ") else ""
      if (length(dropped) == 0) {
        div(
          style = "color: #2e7d32; margin-bottom: 4px;",
          paste0(prefix, "All batches have at least 3 distinct timepoints in the ",
                 "selected configuration.")
        )
      } else {
        div(
          style = "color: #b26a00; margin-bottom: 4px;",
          tags$strong(paste0(
            prefix,
            "Batches with fewer than 3 distinct timepoints (dropped from both analyses): "
          )),
          paste(dropped, collapse = "; ")
        )
      }
    })
    div(style = "margin-bottom: 10px;", notes)
  })

  # Report the factor-level combinations that will NOT be analysed because
  # fewer than 3 batch units survive the timepoint drop. Same rule the two
  # engines apply, so this note predicts exactly what the results will show.
  output$small_groups_note <- renderUI({
    req(raw_data())
    resp <- responses()
    if (length(resp) == 0) return(NULL)
    bc <- batch_col()
    tc <- time_col()
    if (is.null(bc) || is.null(tc)) return(NULL)
    bum <- if (is.null(input$batch_unit_mode)) "batch_only" else input$batch_unit_mode
    multi <- length(resp) > 1
    notes <- lapply(resp, function(r) {
      dropped <- small_groups_report(
        raw_data(), response_col = r, time_col = tc, batch_col = bc,
        poolable = input$poolable, nonpoolable = input$nonpoolable,
        batch_unit_mode = bum
      )
      if (length(dropped) == 0) return(NULL)
      div(
        style = "color: #b26a00; margin-bottom: 4px;",
        tags$strong(paste0(
          if (multi) paste0(r, ": ") else "",
          "Factor-level combination(s) not analysed (fewer than 3 batch units): "
        )),
        paste(dropped, collapse = "; ")
      )
    })
    notes <- notes[!vapply(notes, is.null, logical(1))]
    if (length(notes) == 0) return(NULL)
    div(
      style = "margin-bottom: 10px;",
      notes,
      tags$div(
        style = "color: #777; font-size: 12px;",
        tags$em(
          "Poolability and stability are only performed for combinations with ",
          "at least 3 batch units, counted after batches with fewer than 3 distinct ",
          "timepoints are dropped. Batch units follow the batch-unit mode."
        )
      )
    )
  })

  # Batch inventory by factor-level combination and total storage duration
  # (the Data Preview counterpart of Table 1 in the house shelf-life reports).
  # One block per selected response, since a batch's last usable timepoint
  # depends on that response's own missing values.
  output$batch_summary_ui <- renderUI({
    req(raw_data())
    resp <- responses()
    if (length(resp) == 0) {
      return(helpText("Select a response variable to see the batch summary."))
    }
    ids <- response_ids()
    tc  <- time_col()
    multi <- length(resp) > 1
    blocks <- lapply(resp, function(r) {
      sid <- if (!is.null(ids[[r]])) ids[[r]] else .safe_file(r)
      tagList(
        if (multi) tags$div(style = "font-weight: bold; margin-top: 8px;", r),
        tags$div(
          style = "font-weight: bold; margin: 4px 0 2px 0;",
          paste0("Batches stored for a total of (",
                 if (is.null(tc)) "time" else tc, "):")
        ),
        DT::dataTableOutput(paste0("batch_summary_", sid))
      )
    })
    do.call(tagList, c(
      list(tags$div(
        style = "font-weight: bold; font-size: 14px; margin-top: 4px;",
        "Number of batches by factor-level combination and storage duration"
      )),
      blocks,
      list(helpText(
        "Counts are batches (not observations); a batch is placed in the ",
        "column of its last timepoint with a usable value for that response. ",
        "Only batches with at least 3 distinct timepoints are counted, so the ",
        "totals agree with n_batches in the stability results; any batch that ",
        "falls short is reported in the \"Excluded\" column. With factors ",
        "selected, a batch is counted once per factor-level combination it ",
        "appears in (the nested batch unit)."
      ))
    ))
  })

  # Register one summary table per response.
  observe({
    resp <- responses()
    if (length(resp) == 0) return()
    rd <- tryCatch(raw_data(), error = function(e) NULL)
    if (is.null(rd)) return()
    ids <- response_ids()
    tc  <- time_col()
    bc  <- batch_col()
    np  <- input$nonpoolable
    pl  <- input$poolable
    for (r in resp) {
      local({
        rr  <- r
        sid <- if (!is.null(ids[[rr]])) ids[[rr]] else .safe_file(rr)
        tbl <- tryCatch(
          batch_duration_summary(rd, response_col = rr, time_col = tc,
                                 batch_col = bc, poolable = pl,
                                 nonpoolable = np),
          error = function(e) NULL
        )
        output[[paste0("batch_summary_", sid)]] <- DT::renderDataTable({
          if (is.null(tbl) || nrow(tbl) == 0) {
            return(DT::datatable(
              data.frame(Note = "No usable rows for this response."),
              rownames = FALSE, options = list(dom = "t")
            ))
          }
          DT::datatable(
            tbl, rownames = FALSE,
            options = list(
              dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
              columnDefs = list(list(className = "dt-center", targets = "_all"))
            )
          )
        })
      })
    }
  })

  # --- 3b. Per-response specification limits --------------------------------
  # One block per selected response: spec side + LSL + USL. Values are seeded
  # from whatever the analyst already typed for that response (isolated), so
  # changing the response selection never wipes limits already entered.
  output$spec_inputs_ui <- renderUI({
    resp <- responses()
    if (length(resp) == 0) {
      return(helpText("Select one or more response variables above."))
    }
    ids <- response_ids()
    blocks <- lapply(resp, function(r) {
      sid <- ids[[r]]
      keep <- function(id, default = NULL) {
        v <- isolate(input[[id]])
        if (is.null(v) || (is.atomic(v) && length(v) == 1 && is.na(v))) default else v
      }
      tagList(
        tags$div(
          style = "font-weight: bold; margin-top: 6px;",
          if (length(resp) > 1) r else paste0(r, " (spec limits)")
        ),
        selectInput(
          paste0("spec_type_", sid), "Specification limits:",
          choices = c(
            "Two-sided (upper and lower)" = "two.sided",
            "Upper limit only"            = "upper",
            "Lower limit only"            = "lower"
          ),
          selected = keep(paste0("spec_type_", sid), "two.sided")
        ),
        fluidRow(
          column(6, numericInput(paste0("lsl_", sid), "Lower spec limit:",
                                 value = keep(paste0("lsl_", sid), NA))),
          column(6, numericInput(paste0("usl_", sid), "Upper spec limit:",
                                 value = keep(paste0("usl_", sid), NA)))
        )
      )
    })
    do.call(tagList, blocks)
  })

  # Resolved spec configuration, keyed by response name. Defaults are used for
  # any response whose inputs have not rendered yet.
  spec_config <- reactive({
    resp <- responses()
    ids  <- response_ids()
    out <- lapply(resp, function(r) {
      sid <- ids[[r]]
      st  <- input[[paste0("spec_type_", sid)]]
      list(
        spec_type = if (is.null(st) || !nzchar(st)) "two.sided" else st,
        lsl       = input[[paste0("lsl_", sid)]],
        usl       = input[[paste0("usl_", sid)]]
      )
    })
    setNames(out, resp)
  })

  # --- 6. Head of data: headers and values centered -------------------------
  output$head_table <- DT::renderDataTable({
    req(processed_data())
    DT::datatable(
      head(processed_data(), 10),
      rownames = FALSE,
      options = list(
        dom = "t",
        # className "dt-center" applies to both the column header (th) and the
        # body cells (td), so headers and values are centered.
        columnDefs = list(list(className = "dt-center", targets = "_all"))
      )
    )
  })

  # --- 7. Poolability assessment (mixed-effects model) ----------------------
  # Run only on button click. The assessment runs once per selected response;
  # the result is a list keyed by response name, each element keeping the
  # single-response shape list(error=, data=) so every consumer is unchanged
  # apart from picking its response first. A failure in one response never
  # stops the others.
  poolability_state <- eventReactive(input$run_poolability, {
    req(processed_data())
    resp <- responses()
    if (length(resp) == 0) {
      return(list("(no response)" = list(
        error = "Select at least one response variable.", data = NULL
      )))
    }

    pd <- processed_data()
    n  <- length(resp)
    withProgress(message = "Poolability assessment", value = 0, {
      out <- lapply(seq_along(resp), function(i) {
        r <- resp[[i]]
        incProgress(0, detail = paste0(r, " (", i, " of ", n, ")"))
        errs <- validate_poolability_inputs(
          response_col   = r,
          time_col       = time_col(),
          batch_col      = batch_col(),
          poolable       = input$poolable,
          nonpoolable    = input$nonpoolable,
          available_cols = names(pd)
        )
        res <- if (length(errs) > 0) {
          list(error = paste(errs, collapse = " "), data = NULL)
        } else {
          result <- tryCatch(
            run_poolability_analysis(
              df              = pd,
              response_col    = r,
              time_col        = time_col(),
              batch_col       = batch_col(),
              poolable        = input$poolable,
              nonpoolable     = input$nonpoolable,
              # Same batch-unit definition as Phase 3, so the >=3 batch-unit
              # eligibility rule drops the same combinations in both phases.
              batch_unit_mode = if (is.null(input$batch_unit_mode)) "batch_only"
                                else input$batch_unit_mode
            ),
            error = function(e) e
          )
          if (inherits(result, "error")) {
            list(error = conditionMessage(result), data = NULL)
          } else {
            list(error = NULL, data = result)
          }
        }
        incProgress(1 / n)
        res
      })
      setNames(out, resp)
    })
  }, ignoreInit = TRUE)

  output$poolability_status <- renderUI({
    if (is.null(input$run_poolability) || input$run_poolability < 1) {
      return(div(
        style = "color: #555; margin-bottom: 10px;",
        "Ready: choose inputs and click Run Poolability Assessment."
      ))
    }
    all_st <- tryCatch(poolability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) == 0) return(NULL)
    n_ok <- sum(vapply(all_st, function(x) is.null(x$error) && !is.null(x$data),
                       logical(1)))
    multi <- length(all_st) > 1
    div(
      style = if (n_ok > 0) "color: #2e7d32; font-weight: bold; margin-bottom: 10px;"
              else "color: #b30000; font-weight: bold; margin-bottom: 10px;",
      if (multi) {
        paste0("Poolability assessment completed for ", n_ok, " of ",
               length(all_st), " responses.")
      } else if (n_ok > 0) {
        "Poolability assessment completed."
      } else {
        paste(all_st[[1]]$error, collapse = " ")
      }
    )
  })

  # --- 7b. Sequential per-response poolability sections ---------------------
  # One "Response i of n" block per selected response, in selection order:
  # decision summary then full ANOVA table. Output ids are suffixed with the
  # response's stable id so they survive a change of selection order.
  output$poolability_sections_ui <- renderUI({
    if (is.null(input$run_poolability) || input$run_poolability < 1) {
      return(helpText("Run the poolability assessment to see per-response results."))
    }
    resp <- responses()
    if (length(resp) == 0) return(NULL)
    ids  <- response_ids()
    n    <- length(resp)
    sections <- lapply(seq_along(resp), function(i) {
      r   <- resp[[i]]
      sid <- ids[[r]]
      tagList(
        tags$div(
          style = "margin-top: 6px;",
          tags$span(style = "font-weight: bold; font-size: 15px;",
                    paste0("Response ", i, " of ", n, ": ", r))
        ),
        uiOutput(paste0("pool_msg_", sid)),
        h5("Decision summary"),
        DT::dataTableOutput(paste0("poolability_table_", sid)),
        uiOutput(paste0("poolability_table_dl_", sid)),
        br(),
        h5("Full ANOVA table"),
        DT::dataTableOutput(paste0("poolability_anova_table_", sid)),
        uiOutput(paste0("poolability_anova_dl_", sid)),
        tags$hr()
      )
    })
    do.call(tagList, sections)
  })

  # Register the two tables (and any per-response error message) per response.
  observe({
    if (is.null(input$run_poolability) || input$run_poolability < 1) return()
    all_st <- tryCatch(poolability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) == 0) return()
    ids <- response_ids()
    for (r in names(all_st)) {
      local({
        rr  <- r
        sid <- if (!is.null(ids[[rr]])) ids[[rr]] else .safe_file(rr)
        st  <- all_st[[rr]]
        empty <- function() DT::datatable(data.frame(), options = list(dom = "t"))

        output[[paste0("pool_msg_", sid)]] <- renderUI({
          if (is.null(st$error)) return(NULL)
          div(style = "color: #b30000; font-weight: bold; margin-bottom: 6px;",
              st$error)
        })

        output[[paste0("poolability_table_", sid)]] <- DT::renderDataTable({
          if (!is.null(st$error) || is.null(st$data)) return(empty())
          DT::datatable(
            st$data$summary,
            rownames = FALSE,
            options = list(
              pageLength = 10,
              columnDefs = list(list(className = "dt-center", targets = "_all"))
            )
          )
        })

        output[[paste0("poolability_anova_table_", sid)]] <- DT::renderDataTable({
          if (!is.null(st$error) || is.null(st$data)) return(empty())
          DT::datatable(
            st$data$anova,
            rownames = FALSE,
            options = list(
              pageLength = 15,
              columnDefs = list(list(className = "dt-center", targets = "_all"))
            )
          ) |> DT::formatRound(
            columns = intersect(c("F-value", "p-value"), names(st$data$anova)),
            digits = 4
          )
        })

        # A CSV per table. Full precision: the 4-dp rounding on the ANOVA
        # display is presentation only.
        dl_btn <- function(id, label) {
          renderUI({
            if (!is.null(st$error) || is.null(st$data)) return(NULL)
            tagList(tags$br(),
                    downloadButton(id, label, class = "btn-sm"))
          })
        }
        csv_handler <- function(df, stem) {
          downloadHandler(
            filename = function() {
              paste0(stem, "_", .safe_file(rr), "_",
                     format(Sys.Date(), "%Y%m%d"), ".csv")
            },
            content = function(file) {
              out <- if (is.data.frame(df)) df else data.frame()
              utils::write.csv(out, file, row.names = FALSE, na = "")
            },
            contentType = "text/csv"
          )
        }

        output[[paste0("poolability_table_dl_", sid)]] <-
          dl_btn(paste0("dl_pool_summary_", sid),
                 "Download decision summary (CSV)")
        output[[paste0("dl_pool_summary_", sid)]] <-
          csv_handler(st$data$summary, "poolability_summary")

        output[[paste0("poolability_anova_dl_", sid)]] <-
          dl_btn(paste0("dl_pool_anova_", sid),
                 "Download ANOVA table (CSV)")
        output[[paste0("dl_pool_anova_", sid)]] <-
          csv_handler(st$data$anova, "poolability_anova")
      })
    }
  })

  # --- 7c. Cross-response poolability downloads -----------------------------
  # One CSV per table type covering every response, with Attribute first.
  output$poolability_downloads_all <- renderUI({
    if (is.null(input$run_poolability) || input$run_poolability < 1) return(NULL)
    all_st <- tryCatch(poolability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) < 2) return(NULL)
    ok <- vapply(all_st, function(x) is.null(x$error) && !is.null(x$data),
                 logical(1))
    if (sum(ok) < 2) return(NULL)
    tagList(
      tags$div(
        style = "margin-bottom: 8px;",
        tags$strong("All responses: "),
        downloadButton("dl_pool_summary_all",
                       "Decision summaries, all responses (CSV)",
                       class = "btn-primary btn-sm"),
        HTML("&nbsp;"),
        downloadButton("dl_pool_anova_all",
                       "ANOVA tables, all responses (CSV)", class = "btn-sm")
      ),
      tags$hr()
    )
  })

  # Bind one poolability element across responses, Attribute as first column.
  .pool_all_csv <- function(which) {
    all_st <- tryCatch(poolability_state(), error = function(e) NULL)
    rows <- list()
    if (is.list(all_st)) {
      for (r in names(all_st)) {
        st <- all_st[[r]]
        if (!is.null(st$error) || is.null(st$data)) next
        df <- st$data[[which]]
        if (!is.data.frame(df) || nrow(df) == 0) next
        rows[[length(rows) + 1]] <- cbind(Attribute = r, df,
                                          stringsAsFactors = FALSE)
      }
    }
    if (length(rows) == 0) data.frame() else .bind_rows_fill(rows)
  }

  output$dl_pool_summary_all <- downloadHandler(
    filename = function() {
      paste0("poolability_summaries_all_responses_",
             format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      utils::write.csv(.pool_all_csv("summary"), file,
                       row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )

  output$dl_pool_anova_all <- downloadHandler(
    filename = function() {
      paste0("poolability_anova_all_responses_",
             format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      utils::write.csv(.pool_all_csv("anova"), file,
                       row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )

  # --- 8. JMP-style stability analysis (Phase 3) ----------------------------
  # Stability can run on its own: it only requires response, time and batch.
  # If a valid poolability assessment exists, its summary is used to split
  # non-poolable factors; otherwise no splitting is applied (single "ALL" group,
  # or grouped only by any selected non-poolable factors).
  # Like poolability, this runs once per selected response and returns a list
  # keyed by response name, each element list(error=, warning=, data=). Spec
  # side and limits are taken from that response's own spec block, so a
  # wrong-side limit blocks only its own response.
  stability_state <- eventReactive(input$run_stability, {
    req(processed_data())
    resp <- responses()
    if (length(resp) == 0) {
      return(list("(no response)" = list(
        error = "Select at least one response variable.", data = NULL
      )))
    }

    # Column requirements are shared by every response.
    common_errs <- character(0)
    if (is.null(time_col()))  common_errs <- c(common_errs, "No time column detected (name should contain 'time').")
    if (is.null(batch_col())) common_errs <- c(common_errs, "No batch column detected (name should contain 'batch').")

    # Use poolability results only if they are available and valid; otherwise
    # proceed without a summary (no factor splitting). Guard the eventReactive
    # so a never-run poolability assessment does not halt stability.
    pool <- if (!is.null(input$run_poolability) && input$run_poolability >= 1) {
      tryCatch(poolability_state(), error = function(e) NULL)
    } else {
      NULL
    }

    pd    <- processed_data()
    specs <- spec_config()
    n     <- length(resp)
    withProgress(message = "Stability analysis", value = 0, {
      out <- lapply(seq_along(resp), function(i) {
        r <- resp[[i]]
        incProgress(0, detail = paste0(r, " (", i, " of ", n, ")"))
        sp <- specs[[r]]
        if (is.null(sp)) sp <- list(spec_type = "two.sided", lsl = NULL, usl = NULL)

        # Spec-side / limit concordance (item 1): contradictions block this
        # response; a missing matching limit only warns (analysis still runs).
        conc <- check_spec_concordance(sp$spec_type, sp$lsl, sp$usl)
        errs <- c(common_errs, conc$error)
        if (length(errs) > 0) {
          incProgress(1 / n)
          return(list(error = paste(errs, collapse = " "), data = NULL))
        }

        # This response's poolability summary, when its assessment succeeded.
        ps <- if (is.list(pool)) pool[[r]] else NULL
        pool_summary <- if (!is.null(ps) && is.null(ps$error) && !is.null(ps$data)) {
          ps$data$summary
        } else {
          NULL
        }

        result <- tryCatch(
          run_stability_analysis(
            df                  = pd,
            response_col        = r,
            time_col            = time_col(),
            batch_col           = batch_col(),
            poolable            = input$poolable,
            nonpoolable         = input$nonpoolable,
            poolability_summary = pool_summary,
            spec_type           = sp$spec_type,
            batch_unit_mode     = input$batch_unit_mode,
            shelf_life          = input$shelf_life,
            lsl                 = sp$lsl,
            usl                 = sp$usl
          ),
          error = function(e) e
        )
        incProgress(1 / n)
        if (inherits(result, "error")) {
          list(error = conditionMessage(result), data = NULL)
        } else {
          list(error = NULL, warning = conc$warning, data = result)
        }
      })
      setNames(out, resp)
    })
  }, ignoreInit = TRUE)

  # --- 8b. Shared accessors -------------------------------------------------
  # Memo-level spec context: the first attribute the memo covers. Per-attribute
  # sides and limits are carried in the per-attribute Results blocks; this only
  # fills the memo's options$spec_type and the shared skeleton.
  disp_spec <- reactive({
    r  <- tryCatch(report_responses(), error = function(e) character(0))
    if (length(r) == 0) r <- responses()
    sc <- spec_config()
    if (length(r) == 0 || is.null(sc[[r[[1]]]])) {
      list(spec_type = "two.sided", lsl = NULL, usl = NULL)
    } else {
      sc[[r[[1]]]]
    }
  })

  # First analysed response, used to seed the memo-level narrative fields.
  stability_first <- reactive({
    st <- tryCatch(stability_state(), error = function(e) NULL)
    if (!is.list(st) || length(st) == 0) return(NULL)
    st[[1]]
  })

  output$stability_status <- renderUI({
    if (is.null(input$run_stability) || input$run_stability < 1) {
      return(div(
        style = "color: #555; margin-bottom: 10px;",
        "Ready: choose the spec side and click Run Stability Analysis. ",
        "Poolability factors are optional; if a poolability assessment has been run, ",
        "its results are used to split non-poolable factors."
      ))
    }
    # Roll up every response's outcome: errors and warnings are reported per
    # response so a failure in one attribute is visible even while another
    # attribute's results are on display.
    all_st <- tryCatch(stability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) == 0) return(NULL)
    multi <- length(all_st) > 1
    lab <- function(nm, txt) if (multi) paste0(nm, ": ", txt) else txt

    err_ui <- lapply(names(all_st), function(nm) {
      e <- all_st[[nm]]$error
      if (is.null(e) || length(e) == 0) return(NULL)
      div(style = "color: #b30000; font-weight: bold; margin-bottom: 4px;",
          lab(nm, paste(e, collapse = " ")))
    })
    warn_ui <- lapply(names(all_st), function(nm) {
      w <- all_st[[nm]]$warning
      if (is.null(w) || length(w) == 0) return(NULL)
      div(style = "color: #b26a00; font-weight: bold; margin-bottom: 4px;",
          lab(nm, paste(w, collapse = " ")))
    })
    n_ok <- sum(vapply(all_st, function(x) is.null(x$error) && !is.null(x$data),
                       logical(1)))
    ok_ui <- if (n_ok > 0) {
      div(
        style = "color: #2e7d32; font-weight: bold; margin-bottom: 10px;",
        if (multi) {
          paste0("Stability analysis completed for ", n_ok, " of ",
                 length(all_st), " responses.")
        } else {
          "Stability analysis completed."
        }
      )
    }
    tagList(err_ui, warn_ui, ok_ui)
  })

  # --- 8c. Sequential per-response stability sections -----------------------
  # One block per selected response, in selection order: summary table + CSV,
  # per-batch (SSSI) detail + per-group CSVs, then the per-group trend plots
  # with PNG/ZIP downloads. Every output id carries the response's stable id,
  # so each attribute owns an independent copy of the whole widget set.
  output$stability_sections_ui <- renderUI({
    if (is.null(input$run_stability) || input$run_stability < 1) {
      return(helpText("Run the stability analysis to see per-response results."))
    }
    all_st <- tryCatch(stability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) == 0) return(NULL)
    resp <- names(all_st)
    ids  <- response_ids()
    n    <- length(resp)
    sections <- lapply(seq_along(resp), function(i) {
      r   <- resp[[i]]
      sid <- if (!is.null(ids[[r]])) ids[[r]] else .safe_file(r)
      st  <- all_st[[r]]
      header <- tags$div(
        style = "margin-top: 6px;",
        tags$span(
          style = "font-weight: bold; font-size: 15px;",
          if (n > 1) paste0("Response ", i, " of ", n, ": ", r) else r
        )
      )
      # A response that failed its own validation shows why, and nothing else.
      if (!is.null(st$error) || is.null(st$data)) {
        return(tagList(
          header,
          div(style = "color: #b30000; font-weight: bold; margin: 6px 0;",
              paste(st$error, collapse = " ")),
          tags$hr()
        ))
      }
      tagList(
        header,
        DT::dataTableOutput(paste0("stability_table_", sid)),
        uiOutput(paste0("stability_table_dl_", sid)),
        br(),
        h5("Per-batch detail (separate-slope / SSSI groups)"),
        uiOutput(paste0("sssi_group_ui_", sid)),
        DT::dataTableOutput(paste0("sssi_batch_table_", sid)),
        uiOutput(paste0("sssi_table_dl_", sid)),
        br(),
        h5("Per-group trend plots"),
        uiOutput(paste0("stability_plots_ui_", sid)),
        tags$hr()
      )
    })
    do.call(tagList, sections)
  })

  # Register every per-response output: summary table, SSSI detail, plots and
  # all their download handlers. Same local()-per-item idiom the plot handlers
  # have always used, extended by one level (response, then group).
  observe({
    if (is.null(input$run_stability) || input$run_stability < 1) return()
    all_st <- tryCatch(stability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) == 0) return()
    ids <- response_ids()

    for (r in names(all_st)) {
      local({
        rr  <- r
        sid <- if (!is.null(ids[[rr]])) ids[[rr]] else .safe_file(rr)
        st  <- all_st[[rr]]
        if (!is.null(st$error) || is.null(st$data)) return()

        summary_df <- st$data$summary
        bts        <- st$data$batch_tables
        specs      <- st$data$plots

        # ---- Summary table + CSV -------------------------------------------
        output[[paste0("stability_table_", sid)]] <- DT::renderDataTable({
          # model_code is sufficient in the table; hide the long selected_model
          # text (kept in the data for the report and failure diagnostics).
          disp <- summary_df[, setdiff(names(summary_df), "selected_model"),
                             drop = FALSE]

          nowrap_cols <- c(
            "n_batches", "n", "alpha", "p_slope", "slopes_poolable",
            "p_intercept", "intercepts_poolable", "model_code", "order_k",
            "slope_SE", "slope_p", "slope_CI_lower", "slope_CI_upper",
            "rmse", "df", "z_alpha", "worst_batch"
          )
          nowrap_i <- which(names(disp) %in% nowrap_cols) - 1L
          note_i   <- which(names(disp) == "note") - 1L

          col_defs <- list()
          if (length(nowrap_i) > 0)
            col_defs <- c(col_defs, list(list(
              className = "dt-center dt-nowrap", targets = nowrap_i
            )))
          if (length(note_i) == 1L)
            col_defs <- c(col_defs, list(list(
              className = "dt-center stab-note-col", targets = note_i
            )))
          col_defs <- c(col_defs, list(list(
            className = "dt-center", targets = "_all"
          )))

          DT::datatable(
            disp,
            rownames = FALSE,
            options = list(
              pageLength = 15,
              scrollX = TRUE,
              autoWidth = FALSE,
              columnDefs = col_defs
            )
          ) |> apply_stability_rounding(disp)
        })

        output[[paste0("stability_table_dl_", sid)]] <- renderUI({
          if (is.null(summary_df) || nrow(summary_df) == 0) return(NULL)
          tagList(
            tags$br(),
            downloadButton(paste0("dl_stability_table_", sid),
                           "Download this stability table (CSV)",
                           class = "btn-primary")
          )
        })

        # Full precision, and keeps selected_model for traceability.
        output[[paste0("dl_stability_table_", sid)]] <- downloadHandler(
          filename = function() {
            paste0("stability_table_", .safe_file(rr), "_",
                   format(Sys.Date(), "%Y%m%d"), ".csv")
          },
          content = function(file) {
            utils::write.csv(summary_df, file, row.names = FALSE, na = "")
          },
          contentType = "text/csv"
        )

        # ---- SSSI per-batch detail -----------------------------------------
        # The group selector appears only when this response has more than one
        # separate-slope group.
        output[[paste0("sssi_group_ui_", sid)]] <- renderUI({
          if (is.null(bts) || length(bts) < 2) return(NULL)
          selectInput(paste0("sssi_group_", sid), "Separate-slope group:",
                      choices = names(bts))
        })

        output[[paste0("sssi_batch_table_", sid)]] <- DT::renderDataTable({
          if (is.null(bts) || length(bts) == 0) {
            return(DT::datatable(
              data.frame(Note = "No separate-slope (SSSI) groups for this response."),
              rownames = FALSE, options = list(dom = "t")
            ))
          }
          sel <- input[[paste0("sssi_group_", sid)]]
          grp <- if (!is.null(sel) && sel %in% names(bts)) sel else names(bts)[1]
          df  <- bts[[grp]]
          nowrap_bt <- c("n", "slope_SE", "slope_p",
                         "slope_CI_lower", "slope_CI_upper",
                         "rmse", "df")
          nowrap_bt_i <- which(names(df) %in% nowrap_bt) - 1L

          col_defs_bt <- list()
          if (length(nowrap_bt_i) > 0)
            col_defs_bt <- c(col_defs_bt, list(list(
              className = "dt-center dt-nowrap", targets = nowrap_bt_i
            )))
          col_defs_bt <- c(col_defs_bt, list(list(
            className = "dt-center", targets = "_all"
          )))

          DT::datatable(
            df, rownames = FALSE,
            caption = paste0("Group: ", grp),
            options = list(
              pageLength = 15, scrollX = TRUE,
              autoWidth = FALSE,
              columnDefs = col_defs_bt
            )
          ) |> apply_stability_rounding(df)
        })

        # One CSV button per separate-slope group, plus a ZIP of this
        # response's SSSI tables when it has more than one.
        output[[paste0("sssi_table_dl_", sid)]] <- renderUI({
          if (is.null(bts) || length(bts) == 0) return(NULL)
          btns <- lapply(seq_along(bts), function(i) {
            tagList(
              downloadButton(paste0("dl_sssi_", sid, "_", i),
                             paste0("Download: ", names(bts)[i], " (CSV)"),
                             class = "btn-sm"),
              HTML("&nbsp;")
            )
          })
          all_btn <- if (length(bts) > 1) {
            tagList(
              tags$br(), tags$br(),
              downloadButton(paste0("dl_sssi_all_", sid),
                             "Download all separate-slope tables for this response (ZIP)",
                             class = "btn-primary")
            )
          }
          do.call(tagList, c(list(tags$br()), btns, list(all_btn)))
        })

        for (i in seq_along(bts)) {
          local({
            idx <- i
            grp <- names(bts)[idx]
            df  <- bts[[idx]]
            output[[paste0("dl_sssi_", sid, "_", idx)]] <- downloadHandler(
              filename = function() {
                paste0("sssi_batch_table_", .safe_file(rr), "_",
                       .safe_file(grp), ".csv")
              },
              content = function(file) {
                utils::write.csv(df, file, row.names = FALSE, na = "")
              },
              contentType = "text/csv"
            )
          })
        }

        output[[paste0("dl_sssi_all_", sid)]] <- downloadHandler(
          filename = function() {
            paste0("sssi_batch_tables_", .safe_file(rr), "_",
                   format(Sys.Date(), "%Y%m%d"), ".zip")
          },
          content = function(file) {
            zip_tables_csv(
              bts, file,
              empty_note = "No separate-slope (SSSI) groups for this response."
            )
          },
          contentType = "application/zip"
        )

        # ---- Per-group trend plots -----------------------------------------
        output[[paste0("stability_plots_ui_", sid)]] <- renderUI({
          if (length(specs) == 0) {
            return(helpText("No plottable models (groups had insufficient data)."))
          }
          plot_tags <- lapply(seq_along(specs), function(i) {
            spec      <- specs[[i]]
            attr_lab  <- if (!is.null(spec$y_lab)) spec$y_lab else "Response"
            group_lab <- if (!is.null(spec$label) && nzchar(spec$label)) spec$label else "ALL"
            group_txt <- if (identical(group_lab, "ALL"))
              "All data (no factor-level split)" else group_lab
            tagList(
              tags$div(
                style = "margin-top: 4px;",
                tags$span(style = "font-weight: bold; font-size: 14px;",
                          paste0("Attribute: ", attr_lab)),
                tags$br(),
                tags$span(style = "color: #555; font-size: 13px;",
                          paste0("Factor-level combination: ", group_txt))
              ),
              plotOutput(paste0("stab_plot_", sid, "_", i), height = "340px"),
              downloadButton(paste0("dl_plot_", sid, "_", i),
                             "Download this plot (PNG)", class = "btn-sm"),
              tags$hr()
            )
          })
          do.call(tagList, c(
            list(
              downloadButton(paste0("dl_all_plots_", sid),
                             "Download all plots for this response (ZIP)",
                             class = "btn-primary"),
              tags$br(), tags$br()
            ),
            plot_tags
          ))
        })

        for (i in seq_along(specs)) {
          local({
            idx  <- i
            spec <- specs[[idx]]
            output[[paste0("stab_plot_", sid, "_", idx)]] <- renderPlot({
              build_stability_plot(spec, show_irl = isTRUE(input$show_irl),
                                   label_limits = isTRUE(input$label_limits))
            })
            output[[paste0("dl_plot_", sid, "_", idx)]] <- downloadHandler(
              filename = function() {
                paste0("stability_plot_", .safe_file(rr), "_",
                       .safe_file(spec$label), ".png")
              },
              content = function(file) {
                ggplot2::ggsave(
                  file,
                  plot = build_stability_plot(spec, annotate = TRUE,
                                              show_irl = isTRUE(input$show_irl),
                                              label_limits = isTRUE(input$label_limits)),
                  width = 9, height = 5, dpi = 150
                )
              }
            )
          })
        }

        output[[paste0("dl_all_plots_", sid)]] <- downloadHandler(
          filename = function() {
            paste0("stability_plots_", .safe_file(rr), "_",
                   format(Sys.Date(), "%Y%m%d"), ".zip")
          },
          content = function(file) {
            zip_plot_specs(specs, file, show_irl = isTRUE(input$show_irl),
                           label_limits = isTRUE(input$label_limits))
          },
          contentType = "application/zip"
        )
      })
    }
  })

  # --- 8c2. Stability Analysis Problems tab ---------------------------------
  # Read-only diagnostics built by R/problems.R from what the engine already
  # returned. Nothing here feeds back into the analysis, the downloads or the
  # memo, so the main results stay exactly as they are.
  output$problems_ui <- renderUI({
    if (is.null(input$run_stability) || input$run_stability < 1) {
      return(helpText("Run the stability analysis to see any problems."))
    }
    all_st <- tryCatch(stability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) == 0) return(NULL)
    ids   <- response_ids()
    resp  <- names(all_st)
    multi <- length(resp) > 1

    blocks <- lapply(seq_along(resp), function(i) {
      r   <- resp[[i]]
      sid <- if (!is.null(ids[[r]])) ids[[r]] else .safe_file(r)
      st  <- all_st[[r]]
      header <- if (multi) {
        tags$div(style = "margin-top: 8px;",
                 tags$span(style = "font-weight: bold; font-size: 15px;",
                           paste0("Response ", i, " of ", length(resp), ": ", r)))
      }
      if (!is.null(st$error) || is.null(st$data)) {
        return(tagList(header,
          div(style = "color: #777; margin: 6px 0;",
              "This response was not analysed, so it has no diagnostics."),
          tags$hr()))
      }
      rep <- tryCatch(build_stability_problem_report(st$data),
                      error = function(e) NULL)
      if (is.null(rep) || rep$n_affected == 0) {
        return(tagList(header,
          div(style = "color: #2e7d32; font-weight: bold; margin: 6px 0;",
              STAB_PROBLEM_NONE),
          tags$hr()))
      }
      expl <- stability_problem_explanation(rep)
      tagList(
        header,
        div(
          style = paste0("background:#fff8e1; border-left:4px solid #b26a00; ",
                         "padding:10px 16px; margin:8px 0; border-radius:3px;"),
          tags$div(style = "font-weight: bold; color:#b26a00;",
                   paste0(rep$n_affected,
                          " group(s) affected in this run")),
          tags$ul(lapply(expl, function(p) tags$li(p)))
        ),
        h5("Stability results for the affected groups, with the resolution applied"),
        DT::dataTableOutput(paste0("prob_table_", sid)),
        uiOutput(paste0("prob_table_dl_", sid)),
        br(),
        h5("The affected groups redrawn without the thin batches"),
        uiOutput(paste0("prob_plots_", sid)),
        tags$hr()
      )
    })
    do.call(tagList, blocks)
  })

  # Register the per-response problem table, its CSV and the problem plots.
  observe({
    if (is.null(input$run_stability) || input$run_stability < 1) return()
    all_st <- tryCatch(stability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) == 0) return()
    ids <- response_ids()

    for (r in names(all_st)) {
      local({
        rr  <- r
        sid <- if (!is.null(ids[[rr]])) ids[[rr]] else .safe_file(rr)
        st  <- all_st[[rr]]
        if (!is.null(st$error) || is.null(st$data)) return()
        rep <- tryCatch(build_stability_problem_report(st$data),
                        error = function(e) NULL)
        if (is.null(rep) || rep$n_affected == 0) return()

        tbl <- rep$table
        output[[paste0("prob_table_", sid)]] <- DT::renderDataTable({
          if (is.null(tbl)) {
            return(DT::datatable(data.frame(), options = list(dom = "t")))
          }
          DT::datatable(
            tbl, rownames = FALSE,
            options = list(
              pageLength = 10, scrollX = TRUE,
              columnDefs = list(list(className = "dt-center", targets = "_all"))
            )
          ) |> apply_stability_rounding(tbl)
        })

        output[[paste0("prob_table_dl_", sid)]] <- renderUI({
          if (is.null(tbl) || nrow(tbl) == 0) return(NULL)
          tagList(tags$br(),
                  downloadButton(paste0("dl_prob_table_", sid),
                                 "Download this table (CSV)", class = "btn-sm"))
        })
        output[[paste0("dl_prob_table_", sid)]] <- downloadHandler(
          filename = function() {
            paste0("stability_problems_", .safe_file(rr), "_",
                   format(Sys.Date(), "%Y%m%d"), ".csv")
          },
          content = function(file) {
            out <- if (is.null(tbl)) data.frame() else tbl
            utils::write.csv(out, file, row.names = FALSE, na = "")
          },
          contentType = "text/csv"
        )

        specs <- rep$specs
        caps  <- rep$captions
        output[[paste0("prob_plots_", sid)]] <- renderUI({
          if (length(specs) == 0) {
            return(helpText("No plottable groups among the affected ones."))
          }
          tags_list <- lapply(seq_along(specs), function(j) {
            tagList(
              plotOutput(paste0("prob_plot_", sid, "_", j), height = "340px"),
              downloadButton(paste0("dl_prob_plot_", sid, "_", j),
                             "Download this plot (PNG)", class = "btn-sm"),
              tags$hr()
            )
          })
          do.call(tagList, tags_list)
        })

        for (j in seq_along(specs)) {
          local({
            jj   <- j
            grp  <- names(specs)[jj]
            spec <- specs[[jj]]
            cap  <- if (!is.null(caps[[grp]])) caps[[grp]] else NULL
            output[[paste0("prob_plot_", sid, "_", jj)]] <- renderPlot({
              build_stability_problem_plot(spec, cap,
                                           show_irl = isTRUE(input$show_irl),
                                           label_limits = isTRUE(input$label_limits))
            })
            output[[paste0("dl_prob_plot_", sid, "_", jj)]] <- downloadHandler(
              filename = function() {
                paste0("stability_problem_plot_", .safe_file(rr), "_",
                       .safe_file(grp), ".png")
              },
              content = function(file) {
                ggplot2::ggsave(
                  file,
                  plot = build_stability_problem_plot(
                    spec, cap, show_irl = isTRUE(input$show_irl),
                    label_limits = isTRUE(input$label_limits)),
                  width = 9, height = 5, dpi = 150
                )
              }
            )
          })
        }
      })
    }
  })

  # --- 8d. Cross-response downloads -----------------------------------------
  # Analysts usually want one file covering every attribute, so the summary
  # tables are also offered as a single CSV with a leading Attribute column,
  # and the plots / SSSI tables as one ZIP with response-prefixed names. Shown
  # only when at least two responses produced results.
  output$stability_downloads_all <- renderUI({
    if (is.null(input$run_stability) || input$run_stability < 1) return(NULL)
    all_st <- tryCatch(stability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) < 2) return(NULL)
    ok <- vapply(all_st, function(x) is.null(x$error) && !is.null(x$data),
                 logical(1))
    if (sum(ok) < 2) return(NULL)
    tagList(
      tags$div(
        style = "margin-bottom: 8px;",
        tags$strong("All responses: "),
        downloadButton("dl_stability_all_csv",
                       "Stability tables, all responses (CSV)",
                       class = "btn-primary btn-sm"),
        HTML("&nbsp;"),
        downloadButton("dl_sssi_all_responses",
                       "SSSI tables, all responses (ZIP)", class = "btn-sm"),
        HTML("&nbsp;"),
        downloadButton("dl_plots_all_responses",
                       "Plots, all responses (ZIP)", class = "btn-sm")
      ),
      tags$hr()
    )
  })

  # One CSV, every response, with Attribute as the first column.
  output$dl_stability_all_csv <- downloadHandler(
    filename = function() {
      paste0("stability_tables_all_responses_",
             format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      all_st <- tryCatch(stability_state(), error = function(e) NULL)
      rows <- list()
      if (is.list(all_st)) {
        for (r in names(all_st)) {
          st <- all_st[[r]]
          if (!is.null(st$error) || is.null(st$data)) next
          df <- st$data$summary
          if (is.null(df) || nrow(df) == 0) next
          rows[[length(rows) + 1]] <- cbind(
            Attribute = r, df, stringsAsFactors = FALSE
          )
        }
      }
      out <- if (length(rows) == 0) data.frame() else .bind_rows_fill(rows)
      utils::write.csv(out, file, row.names = FALSE, na = "")
    },
    contentType = "text/csv"
  )

  output$dl_sssi_all_responses <- downloadHandler(
    filename = function() {
      paste0("sssi_batch_tables_all_responses_",
             format(Sys.Date(), "%Y%m%d"), ".zip")
    },
    content = function(file) {
      all_st <- tryCatch(stability_state(), error = function(e) NULL)
      tables <- list()
      if (is.list(all_st)) {
        for (r in names(all_st)) {
          st <- all_st[[r]]
          if (!is.null(st$error) || is.null(st$data)) next
          bts <- st$data$batch_tables
          for (nm in names(bts)) {
            tables[[paste0(.safe_file(r), "_", nm)]] <- bts[[nm]]
          }
        }
      }
      zip_tables_csv(
        tables, file,
        empty_note = "No separate-slope (SSSI) groups in this analysis."
      )
    },
    contentType = "application/zip"
  )

  output$dl_plots_all_responses <- downloadHandler(
    filename = function() {
      paste0("stability_plots_all_responses_",
             format(Sys.Date(), "%Y%m%d"), ".zip")
    },
    content = function(file) {
      all_st <- tryCatch(stability_state(), error = function(e) NULL)
      flat <- list()
      if (is.list(all_st)) {
        for (r in names(all_st)) {
          st <- all_st[[r]]
          if (!is.null(st$error) || is.null(st$data)) next
          for (s in st$data$plots) {
            nm <- paste0(.safe_file(r), "_", .safe_file(s$label))
            flat[[nm]] <- s
          }
        }
      }
      zip_plot_specs(flat, file, show_irl = isTRUE(input$show_irl),
                     label_limits = isTRUE(input$label_limits))
    },
    contentType = "application/zip"
  )

  # GxP traceability footer: stamp the R and key package versions (versions
  # only) so any printout or export of the summary carries the computational
  # environment. Always shown; independent of whether an analysis has run.
  output$gxp_footer <- renderUI({
    stamp <- gxp_version_stamp()
    tags$div(
      style = "color: #777; font-size: 11px; margin-top: 6px;",
      tags$strong("GxP traceability — computational environment"),
      tags$br(),
      stamp$r,
      tags$br(),
      paste(stamp$packages, collapse = "  |  ")
    )
  })

  # --- 9. Generate Report tab -----------------------------------------------
  # Self-contained, read-only consumer of the analysis reactives. Everything is
  # guarded with tryCatch/defensive checks so a report error renders a friendly
  # message and never disturbs the Data Preview / Poolability / Stability tabs.

  # Metadata assembled from the report-tab inputs + analysis context.
  report_metadata <- reactive({
    tc <- tryCatch(time_col(),  error = function(e) NULL)
    bc <- tryCatch(batch_col(), error = function(e) NULL)
    list(
      date = input$rpt_date, to = input$rpt_to, performed_by = input$rpt_performed_by,
      verified_by = input$rpt_verified_by, cc = input$rpt_cc, subject = input$rpt_subject,
      generic_name = input$rpt_generic_name, trade_name = input$rpt_trade_name,
      ds_or_dp = input$rpt_ds_dp, market = input$rpt_market,
      storage_condition = input$rpt_storage_condition,
      package_strength = input$rpt_package_strength,
      request_site = input$rpt_request_site, requesting_team = input$rpt_requesting_team,
      submission = input$rpt_submission, data_type = input$rpt_data_type,
      data_age = input$rpt_data_age, n_release_lots = input$rpt_release_lots,
      purpose = input$rpt_purpose, data_path = input$rpt_data_path,
      analysis_path = input$rpt_analysis_path, spec_source = input$rpt_spec_source,
      # Memo-level attribute context: every attribute the memo covers, so the
      # shared prose (data handling, background) names them all. Per-attribute
      # facts and limits live in the per-attribute Results blocks.
      response = paste(report_responses(), collapse = ", "),
      attribute = paste(report_responses(), collapse = ", "),
      time_col = tc, batch_col = bc, spec_type = disp_spec()$spec_type,
      lsl = disp_spec()$lsl, usl = disp_spec()$usl,
      shelf_life = input$shelf_life
    )
  })

  # --- 9a. Report scope + per-attribute narrative ---------------------------
  # Every response that produced results is offered, pre-ticked; unticking one
  # drops it from the memo without re-running the analysis.
  report_available <- reactive({
    all_st <- tryCatch(stability_state(), error = function(e) NULL)
    if (!is.list(all_st) || length(all_st) == 0) return(character(0))
    ok <- vapply(all_st, function(x) is.null(x$error) && !is.null(x$data),
                 logical(1))
    names(all_st)[ok]
  })

  # Responses actually included in the memo, in analysis order.
  report_responses <- reactive({
    avail <- report_available()
    if (length(avail) == 0) return(character(0))
    sel <- input$rpt_attrs
    if (is.null(sel)) return(avail)          # default: all of them
    keep <- avail[avail %in% sel]
    if (length(keep) == 0) character(0) else keep
  })

  output$rpt_scope_ui <- renderUI({
    avail <- report_available()
    if (length(avail) == 0) {
      return(helpText("Run a Stability Analysis to choose the attributes."))
    }
    if (length(avail) == 1) {
      return(helpText(paste0("Attribute: ", avail)))
    }
    checkboxGroupInput(
      "rpt_attrs", "Attributes to include (in this order):",
      choices = avail,
      selected = if (is.null(input$rpt_attrs)) avail else input$rpt_attrs
    )
  })

  # Per-attribute Results intro + closing sentence. Left blank, each falls back
  # to the generated narrative for that attribute.
  output$rpt_attr_narrative_ui <- renderUI({
    resp <- report_responses()
    if (length(resp) == 0) return(NULL)
    ids <- response_ids()
    blocks <- lapply(resp, function(r) {
      sid <- if (!is.null(ids[[r]])) ids[[r]] else .safe_file(r)
      tagList(
        tags$div(style = "font-weight: bold; margin-top: 8px;", r),
        textAreaInput(paste0("rpt_results_intro_", sid), "Results intro",
                      rows = 3,
                      value = isolate(input[[paste0("rpt_results_intro_", sid)]])),
        textAreaInput(paste0("rpt_attr_conclusion_", sid),
                      "Closing sentence for this attribute", rows = 2,
                      value = isolate(input[[paste0("rpt_attr_conclusion_", sid)]]))
      )
    })
    do.call(tagList, blocks)
  })

  # Per-attribute inputs for build_multi_report_model(), in memo order.
  report_attribute_inputs <- reactive({
    resp <- report_responses()
    if (length(resp) == 0) return(list())
    all_st <- tryCatch(stability_state(), error = function(e) NULL)
    pool_all <- if (!is.null(input$run_poolability) && input$run_poolability >= 1) {
      tryCatch(poolability_state(), error = function(e) NULL)
    } else NULL
    specs <- spec_config()
    ids   <- response_ids()

    out <- lapply(resp, function(r) {
      st <- if (is.list(all_st)) all_st[[r]] else NULL
      if (is.null(st) || !is.null(st$error) || is.null(st$data)) return(NULL)
      ps <- if (is.list(pool_all)) pool_all[[r]] else NULL
      pool_summary <- if (!is.null(ps) && is.null(ps$error) && !is.null(ps$data))
                        ps$data$summary else NULL
      sp  <- specs[[r]]
      sid <- if (!is.null(ids[[r]])) ids[[r]] else .safe_file(r)
      typed <- function(id) {
        v <- input[[id]]
        if (!is.null(v) && nzchar(trimws(v))) v else NULL
      }
      list(
        attribute           = r,
        stability_summary   = st$data$summary,
        poolability_summary = pool_summary,
        plots               = st$data$plots,
        narrative = list(
          results_intro   = typed(paste0("rpt_results_intro_", sid)),
          attr_conclusion = typed(paste0("rpt_attr_conclusion_", sid))
        ),
        spec_type = if (is.null(sp)) "two.sided" else sp$spec_type,
        lsl       = if (is.null(sp)) NULL else sp$lsl,
        usl       = if (is.null(sp)) NULL else sp$usl
      )
    })
    out[!vapply(out, is.null, logical(1))]
  })

  # Editable narrative: start from build_narrative() defaults, then override
  # with any non-empty narrative fields the analyst has typed. Depending on the
  # narrative inputs makes the preview update live as the fields are edited.
  report_narrative_rx <- reactive({
    base <- list()
    if (!is.null(input$run_stability) && input$run_stability >= 1) {
      st <- stability_first()
      if (!is.null(st) && is.null(st$error) && !is.null(st$data)) {
        g <- tryCatch(build_narrative(st$data$summary, report_metadata()),
                      error = function(e) NULL)
        if (is.list(g)) base <- g
      }
    }
    # Memo-level prose only; the Results intro is per attribute (section 9a).
    fields <- c(summary = "rpt_summary", purpose = "rpt_purpose",
                background = "rpt_background", data_handling_intro = "rpt_data_handling",
                methodology = "rpt_methodology", conclusion = "rpt_conclusion")
    for (f in names(fields)) {
      v <- input[[fields[[f]]]]
      if (!is.null(v) && nzchar(trimws(v))) base[[f]] <- v
    }
    base
  })

  # Build the report model from the completed analysis; NULL until ready. One
  # memo covering every included attribute, with the Results block repeated
  # per attribute and tables numbered sequentially.
  report_model_rx <- reactive({
    if (is.null(input$run_stability) || input$run_stability < 1) return(NULL)
    attrs <- report_attribute_inputs()
    if (length(attrs) == 0) return(NULL)
    pd   <- tryCatch(processed_data(), error = function(e) NULL)
    meta <- report_metadata()
    nar  <- report_narrative_rx()
    build_multi_report_model(attrs, nar, meta, pd)
  })

  # Seed the editable narrative fields from build_narrative() when a stability
  # run completes. Only fills fields that are currently empty, so user edits are
  # never overwritten on a re-run.
  observeEvent(input$run_stability, {
    st <- stability_first()
    if (is.null(st) || !is.null(st$error) || is.null(st$data)) return()
    nar <- tryCatch(build_narrative(st$data$summary, report_metadata()),
                    error = function(e) NULL)
    if (is.null(nar)) return()
    seed_area <- function(id, val) {
      cur <- input[[id]]
      if (is.null(cur) || !nzchar(trimws(cur))) updateTextAreaInput(session, id, value = val)
    }
    seed_text <- function(id, val) {
      cur <- input[[id]]
      if (is.null(cur) || !nzchar(trimws(cur))) updateTextInput(session, id, value = val)
    }
    seed_text("rpt_purpose",       nar$purpose)
    seed_area("rpt_summary",       nar$summary)
    seed_area("rpt_background",    nar$background)
    seed_area("rpt_data_handling", nar$data_handling_intro)
    seed_area("rpt_methodology",   nar$methodology)
    seed_area("rpt_conclusion",    nar$conclusion)
    # The per-attribute Results fields are intentionally left empty: each falls
    # back to the narrative generated for its own attribute, with that
    # attribute's own table numbers.
  }, ignoreInit = TRUE)

  # Optional data-lock form: parse on upload and seed EMPTY metadata fields.
  # Fully optional - a missing/unreadable form or absent field leaves the
  # placeholder in place. tryCatch-guarded so a bad form never disturbs analysis.
  observeEvent(input$rpt_form, {
    f <- input$rpt_form
    if (is.null(f) || is.null(f$datapath)) return()
    fields <- tryCatch(parse_datalock_form(f$datapath, tools::file_ext(f$name)),
                       error = function(e) list())
    if (length(fields) == 0) return()
    seed_if_empty <- function(id, val) {
      if (is.null(val) || !nzchar(trimws(val))) return()
      cur <- input[[id]]
      if (is.null(cur) || !nzchar(trimws(cur))) updateTextInput(session, id, value = val)
    }
    seed_if_empty("rpt_generic_name",      fields$generic_name)
    seed_if_empty("rpt_trade_name",        fields$trade_name)
    seed_if_empty("rpt_market",            fields$market)
    seed_if_empty("rpt_storage_condition", fields$storage_condition)
    seed_if_empty("rpt_package_strength",  fields$package_strength)
    seed_if_empty("rpt_request_site",      fields$request_site)
    seed_if_empty("rpt_to",                fields$to)
    seed_if_empty("rpt_purpose",           fields$purpose)
    seed_if_empty("rpt_data_age",          fields$data_age)
    seed_if_empty("rpt_release_lots",      fields$n_release_lots)
    if (!is.null(fields$ds_or_dp) && nzchar(fields$ds_or_dp)) {
      updateSelectInput(session, "rpt_ds_dp", selected = fields$ds_or_dp)
    }
  }, ignoreInit = TRUE)

  # Live memo preview (mirrors the downloadable Word file).
  output$rpt_preview <- renderUI({
    if (is.null(input$run_stability) || input$run_stability < 1) {
      return(tags$div(
        style = "color: #555;",
        "Run a Stability Analysis first, then return here to preview the memo."
      ))
    }
    tryCatch({
      model <- report_model_rx()
      if (is.null(model)) {
        tags$div(
          style = "color: #b30000; font-weight: bold;",
          "Stability analysis has not completed successfully. Run it on the Stability tab."
        )
      } else {
        render_report_html(model)
      }
    }, error = function(e) {
      tags$div(
        style = "color: #b30000;",
        paste("Report preview error:", conditionMessage(e))
      )
    })
  })

  # Download the memo as a Word .docx built from the current (edited) model.
  # Filename is derived from the Subject field (sanitised).
  output$rpt_download <- downloadHandler(
    filename = function() {
      subj <- input$rpt_subject
      base <- if (!is.null(subj) && nzchar(trimws(subj))) trimws(subj) else "Stability_Report"
      base <- gsub("[^A-Za-z0-9._ -]", "_", base)
      base <- gsub("\\s+", "_", base)
      base <- gsub("_+", "_", base)
      paste0(base, ".docx")
    },
    content = function(file) {
      model <- report_model_rx()
      if (is.null(model)) {
        stop("Run a Stability Analysis before downloading the report.")
      }
      render_report_docx(model, file)
    }
  )
}
