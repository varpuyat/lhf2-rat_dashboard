# =============================================================================
# LHF2 RAT — LGU quick-summary dashboard
#
# Local:   open this file in RStudio and click "Run App"
# Hosted:  see deploy.R and README.md
#
# Two views:
#   LGU view   (LGU access code)  — its own one-page summary and the reading guide
#   Team view  (team code, or local use with no codes set up) — every LGU,
#              all-answers table, data status, refresh, upload
# =============================================================================

if (.Platform$OS.type != "windows" && !grepl("UTF-8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE))
  invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8")))

pkgs <- c("shiny", "bslib", "dplyr", "tidyr", "readxl", "ggplot2",
          "stringdist", "base64enc", "htmltools")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Please install: install.packages(c(",
                          paste0('"', missing, '"', collapse = ", "), "))")

library(shiny)
library(bslib)
source("R/rat_core.R",   encoding = "UTF-8")
source("R/rat_text.R",   encoding = "UTF-8")
source("R/rat_page.R",   encoding = "UTF-8")
source("R/data_source.R", encoding = "UTF-8")

# ---- UI ---------------------------------------------------------------------------

ui <- page_sidebar(
  title = "RAT — LGU summaries",
  theme = bs_theme(version = 5, primary = "#0a6aa6",
                   base_font = font_collection("Segoe UI", "Helvetica Neue", "Arial", "sans-serif")),
  tags$head(
    tags$link(rel = "stylesheet", href = "rat_page.css"),
    tags$style(HTML("
      .preview-wrap { background:#e9ecef; padding:16px 0; overflow:auto; }
      .guide-wrap { max-width: 760px; font-size: 1.02rem; }
      .guide-wrap .g-sec { margin-bottom: 16px; }
      .guide-wrap .h { font-weight:700; font-size:1.1rem; color:#10283d; border-bottom:1px solid #dfe3e7; margin-bottom:6px; }
      .login-card { max-width: 420px; margin: 60px auto; }
      table.items { font-size: .85rem; }
      table.items td, table.items th { padding: 4px 6px; vertical-align: top; border-bottom: 1px solid #eee; }
      table.items .num { text-align: right; white-space: nowrap; }
      .sw { display:inline-block; width:10px; height:10px; border-radius:2px; margin-right:3px; vertical-align:middle; }
      .status-box { font-size: .82rem; color:#3c4650; }
      .lgu-name { font-weight: 700; font-size: 1.1rem; color:#10283d; }
      .toolbar { display:flex; gap:8px; padding: 8px 4px 10px; }
      @media (max-width: 760px) {
        .preview-wrap { padding: 0; background: #fff; }
        .bslib-page-title { font-size: 1.15rem; }
        .card-body { padding: 8px; }
      }
    ")),
    tags$script(HTML("
      Shiny.addCustomMessageHandler('rat-print', function(html){
        var w = window.open('', '_blank');
        if(!w){ alert('Your browser blocked the print window. Use “Download summary” and print the file instead.'); return; }
        w.document.open(); w.document.write(html); w.document.close();
        w.onload = function(){ setTimeout(function(){ w.focus(); w.print(); }, 300); };
      });
      $(document).on('shiny:value', function(e){ if(e.name === 'preview') setTimeout(function(){ if(window.ratFitPages) ratFitPages(); }, 200); });
      $(document).on('keyup', '#code', function(e){ if(e.key === 'Enter') $('#login').click(); });
    ")),
    tags$script(fit_script)
  ),
  sidebar = sidebar(width = 320, uiOutput("side")),
  uiOutput("main")
)

# ---- Server -----------------------------------------------------------------------

server <- function(input, output, session) {

  access <- load_access()
  user <- reactiveVal(if (access$open) list(role = "team", psgc10 = NULL) else NULL)
  is_team <- reactive(!is.null(user()) && user()$role == "team")

  # --- sign in -------------------------------------------------------------------
  observeEvent(input$login, {
    u <- check_code(input$code, access)
    if (is.null(u)) showNotification("That code was not recognised. Please check it and try again.", type = "error")
    else user(u)
  })
  observeEvent(input$logout, { user(NULL); session$reload() })

  # --- data -------------------------------------------------------------------------
  raw_v <- reactiveVal(NULL)
  load_raw <- function(force = FALSE) {
    r <- tryCatch(read_responses(force = force),
                  error = function(e) { showNotification(conditionMessage(e), type = "error", duration = NULL); NULL })
    if (!is.null(r)) raw_v(r)
  }
  observeEvent(user(), { if (!is.null(user()) && is.null(raw_v())) load_raw() }, ignoreNULL = FALSE)
  observeEvent(input$refresh, {
    withProgress(message = "Getting the latest responses…", value = 0.5, load_raw(force = TRUE))
    showNotification("Responses updated.", type = "message")
  })
  observeEvent(input$upload, {
    r <- tryCatch({
      x <- deidentify(readxl::read_excel(input$upload$datapath, sheet = rat_config$responses_sheet,
                                         .name_repair = "minimal"))
      attr(x, "source_label") <- paste(input$upload$name, "(uploaded, this session only)"); x
    }, error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (!is.null(r)) raw_v(r)
  })

  dat <- reactive({
    req(raw_v())
    withProgress(message = "Preparing summaries…", value = 0.6,
      load_rat_data(raw_v(), paths$psgc, paths$crosswalk, fixes = read_name_fixes()))
  })

  current_lgu <- reactive({
    req(user())
    if (user()$role == "lgu") user()$psgc10 else input$lgu
  })

  observeEvent(dat(), {
    if (!is_team()) return()
    idx <- dat()$lgu_index
    ch <- setNames(idx$psgc10, sprintf("%s (%d)", idx$label, idx$n_usable))
    cur <- isolate(input$lgu)
    sel <- if (!is.null(cur) && cur %in% idx$psgc10) cur else idx$psgc10[which.max(idx$last)]
    updateSelectizeInput(session, "lgu", choices = ch, selected = sel)
  })

  observeEvent(list(current_lgu(), dat()), {
    req(current_lgu() %in% dat()$lgu_index$psgc10)
    r <- dat()$lgu_index %>% filter(psgc10 == current_lgu())
    updateDateRangeInput(session, "dates", start = as.Date(r$first), end = as.Date(r$last),
                         min = as.Date(r$first), max = as.Date(r$last))
  })

  summ <- reactive({
    req(current_lgu())
    validate(need(current_lgu() %in% dat()$lgu_index$psgc10,
                  "No responses found for this LGU yet."))
    d1 <- if (length(input$dates) == 2) input$dates[1] else NULL
    d2 <- if (length(input$dates) == 2) input$dates[2] else NULL
    summarise_lgu(dat(), current_lgu(), d1, d2)
  })

  pages <- reactive({
    s <- summ()
    validate(need(s$enough, sprintf(
      "Only %d response(s) in the selected dates. At least %d are needed for a summary.",
      s$n_usable, rat_config$min_lgu_n)))
    tagList(build_summary_page(s, show_reference = is_team() && isTRUE(input$show_ref)),
            if (!isFALSE(input$guide_page)) build_guide_page(s$info$lgu_name))
  })
  doc_title <- reactive(sprintf("RAT summary - %s", summ()$info$lgu_name))

  # --- sidebar ------------------------------------------------------------------------
  output$side <- renderUI({
    if (is.null(user())) return(p("Enter the access code you received from the LHF2 team."))
    common <- tagList(
      dateRangeInput("dates", "Answers submitted between", start = NULL, end = NULL),
      checkboxInput("guide_page", "Include page 2 (how to read)", TRUE)
    )
    if (!is_team()) {
      info <- dat()$lgu_index %>% filter(psgc10 == user()$psgc10)
      return(tagList(div(class = "lgu-name", info$lgu_name), p(class = "text-muted small", info$lgu_kind),
                     common, hr(), actionLink("logout", "Sign out")))
    }
    tagList(
      selectizeInput("lgu", "LGU", choices = NULL, options = list(placeholder = "Type to search…")),
      common,
      checkboxInput("show_ref", "Show other LGUs’ average (internal only)", FALSE),
      hr(),
      actionButton("refresh", "Get latest responses", icon = icon("rotate")),
      fileInput("upload", "Or use a workbook (this session only)", accept = ".xlsx"),
      div(class = "status-box", uiOutput("status")),
      if (!access$open) actionLink("logout", "Sign out")
    )
  })

  # --- main ---------------------------------------------------------------------------
  output$main <- renderUI({
    if (is.null(user())) return(
      card(class = "login-card", card_header("Sign in"),
           passwordInput("code", "Access code"),
           actionButton("login", "Open my summary", class = "btn-primary"),
           p(class = "small text-muted mt-2", "Each LGU has its own code. No code? Contact the LHF2 team.")))
    tabs <- list(
      nav_panel("Summary",
        div(class = "toolbar",
            downloadButton("dl", "Download", class = "btn-primary btn-sm"),
            actionButton("print", "Print / PDF", icon = icon("print"), class = "btn-sm")),
        div(class = "preview-wrap", uiOutput("preview"))),
      nav_panel("How to read it", div(class = "guide-wrap p-3", uiOutput("guide"))))
    if (is_team()) tabs <- c(tabs, list(
      nav_panel("All answers", div(class = "p-2", uiOutput("items_tbl"))),
      nav_panel("About the data", div(class = "p-3", uiOutput("about")))))
    do.call(navset_card_underline, tabs)
  })

  output$preview <- renderUI(pages())
  # The sidebar starts folded on phones; keep its inputs (LGU picker, dates)
  # alive even while hidden, or the summary would never be drawn.
  outputOptions(output, "side", suspendWhenHidden = FALSE)

  output$dl <- downloadHandler(
    filename = function() sprintf("RAT_summary_%s_%s.html",
                                  gsub("[^A-Za-z0-9]+", "_", summ()$info$lgu_name), format(Sys.Date(), "%Y-%m-%d")),
    content = function(file) writeLines(standalone_html(pages(), doc_title()), file, useBytes = TRUE)
  )
  observeEvent(input$print, session$sendCustomMessage("rat-print", standalone_html(pages(), doc_title())))

  output$guide <- renderUI(tagList(lapply(guide_sections(), function(sc)
    div(class = "g-sec", div(class = "h", sc$h), lapply(sc$p, function(t) p(HTML(t)))))))

  # --- team-only tabs -------------------------------------------------------------------
  output$items_tbl <- renderUI({
    req(is_team())
    s <- summ()
    it <- s$items %>% left_join(if (!is.null(s$groups)) s$groups else tibble(item = character()), by = "item")
    sw <- function(k) span(class = "sw", style = paste0("background:", rating_cols[[k]]))
    tagList(
      p(class = "small text-muted", "For the team and for the full report. Averages leave out “Don’t know” and “N/A”. ",
        if (s$show_groups) "Group averages shown (each group has at least 3 respondents)." else
          sprintf("Group averages hidden (fewer than %d respondents in a group).", rat_config$min_group_n)),
      tags$table(class = "items table",
        tags$thead(tags$tr(tags$th("Item"), tags$th("What 1 and 2 mean"), tags$th(class = "num", "Avg"), tags$th(class = "num", "n"),
                           tags$th(class = "num", sw("0"), "0"), tags$th(class = "num", sw("1"), "1"),
                           tags$th(class = "num", sw("2"), "2"), tags$th(class = "num", sw("3"), "3"),
                           tags$th(class = "num", sw("DK"), "DK"),
                           if (s$show_groups) tagList(tags$th(class = "num", "Health"), tags$th(class = "num", "Other")))),
        tags$tbody(lapply(seq_len(nrow(it)), function(i) {
          r <- it[i, ]
          tags$tr(tags$td(tags$b(r$item), " ", item_short[[r$item]]),
                  tags$td(class = "small", "1: ", item_anchors[[r$item]][2], tags$br(), "2: ", item_anchors[[r$item]][3]),
                  tags$td(class = "num", tags$b(ifelse(is.na(r$mean), "—", fmt2(r$mean)))),
                  tags$td(class = "num", r$n), tags$td(class = "num", r$n0), tags$td(class = "num", r$n1),
                  tags$td(class = "num", r$n2), tags$td(class = "num", r$n3), tags$td(class = "num", r$n_dk),
                  if (s$show_groups) tagList(
                    tags$td(class = "num", ifelse(is.na(r$h_mean), "—", sprintf("%s (%d)", fmt2(r$h_mean), r$h_n))),
                    tags$td(class = "num", ifelse(is.na(r$o_mean), "—", sprintf("%s (%d)", fmt2(r$o_mean), r$o_n)))))
        }))))
  })

  output$status <- renderUI({
    req(is_team()); d <- dat()
    tagList(tags$b("Data: "), d$responses_file, tags$br(),
            sprintf("%d responses · %d LGUs", nrow(d$resp), nrow(d$lgu_index)), tags$br(),
            if (nrow(d$review) > 0) span(style = "color:#9c3d0c",
              sprintf("%d LGU name(s) need checking (%d response(s) not matched) — see About the data.",
                      nrow(d$review), d$n_unresolved)))
  })

  output$dl_review <- downloadHandler(
    filename = function() sprintf("RAT_names_to_check_%s.csv", format(Sys.Date(), "%Y-%m-%d")),
    content = function(file) write.csv(dat()$review, file, row.names = FALSE, fileEncoding = "UTF-8"))

  output$about <- renderUI({
    req(is_team()); d <- dat(); s <- summ()
    tagList(
      h5("How the numbers are produced"),
      tags$ul(
        tags$li("Item averages are simple averages of 0–3 ratings. “Don’t know”, “N/A” and blanks are left out, never counted as zero."),
        tags$li("Responses with no ratings at all are left out. This LGU: ", s$n_excluded, "."),
        tags$li("Unweighted, so slightly different from the involvement-weighted scores in RAT_Processing_fixed.Rmd."),
        tags$li("Health group = ", paste(rat_config$health_offices, collapse = ", "),
                ". Judgment calls: data/respondent_group_overrides.csv",
                sprintf(" (%d applied in this LGU).", sum(s$d$group_override))),
        tags$li("Names, designations and written comments are removed as soon as data is read.")),
      h5("Matching respondents to LGUs"),
      p("Same override tables as the pipeline (source: ", tags$code(d$overrides_source), "). ",
        "Difference: hospital respondents of an HUC/ICC stay with the city."),
      h5("LGU names that need checking"),
      if (nrow(d$review)) tagList(
        p(class = "small", "To correct one, add a row to the name-fixes sheet (or data/name_fixes.csv): ",
          tags$b("typed_name"), " exactly as shown, ", tags$b("province"), " (or blank for any), and ",
          tags$b("lgu"), " — the correct LGU as listed in the form options (e.g. \u201cIloilo City\u201d) ",
          "or its PSGC code. Then click Get latest responses."),
        downloadButton("dl_review", "Download this list (CSV)", class = "btn-sm mb-2"),
        tags$table(class = "items table",
          tags$thead(tags$tr(lapply(c("Issue", "Typed name", "LGU type", "Province", "Responses", "Now counted under", "Suggested LGU"), tags$th))),
          tags$tbody(lapply(seq_len(nrow(d$review)), function(i) {
            r <- d$review[i, ]
            tags$tr(lapply(c(r$issue, r$typed_name, r$lgu_type, r$province, r$responses,
                             ifelse(is.na(r$assigned), "— (left out)", r$assigned),
                             ifelse(is.na(r$suggestion), "", r$suggestion)), tags$td))
          }))))
      else p("Every response was matched to an LGU with no issues."),
      h5("Access"),
      p(if (access$open) "Open mode: no access codes set up (fine for local use; set codes before sharing a URL)."
        else sprintf("%d LGU codes loaded%s.", if (is.null(access$codes)) 0 else nrow(access$codes),
                     if (is.na(access$team_code)) "; no team code set" else "; team code set")),
      p(class = "text-muted small", sprintf("Loaded %s.", format(d$loaded_at, "%d %b %Y %H:%M")))
    )
  })
}

shinyApp(ui, server)
