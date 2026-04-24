library(shiny)

# ---- Small inline SVG icons (tree-shaken, no external deps) --------------
icon_svg <- function(path, size = 18, stroke = "currentColor") {
  tags$svg(
    xmlns = "http://www.w3.org/2000/svg", width = size, height = size,
    viewBox = "0 0 24 24", fill = "none", stroke = stroke,
    `stroke-width` = "2", `stroke-linecap` = "round", `stroke-linejoin` = "round",
    HTML(path)
  )
}
icon_calendar  <- function() icon_svg('<rect x="3" y="4" width="18" height="18" rx="2"/><path d="M16 2v4M8 2v4M3 10h18"/>')
icon_users     <- function() icon_svg('<path d="M16 21v-2a4 4 0 0 0-4-4H6a4 4 0 0 0-4 4v2"/><circle cx="9" cy="7" r="4"/><path d="M22 21v-2a4 4 0 0 0-3-3.87"/><path d="M16 3.13a4 4 0 0 1 0 7.75"/>')
icon_upload    <- function() icon_svg('<path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="17 8 12 3 7 8"/><line x1="12" y1="3" x2="12" y2="15"/>')
icon_database  <- function() icon_svg('<ellipse cx="12" cy="5" rx="9" ry="3"/><path d="M3 5v14c0 1.66 4 3 9 3s9-1.34 9-3V5"/><path d="M3 12c0 1.66 4 3 9 3s9-1.34 9-3"/>')
icon_sliders   <- function() icon_svg('<line x1="4" y1="21" x2="4" y2="14"/><line x1="4" y1="10" x2="4" y2="3"/><line x1="12" y1="21" x2="12" y2="12"/><line x1="12" y1="8" x2="12" y2="3"/><line x1="20" y1="21" x2="20" y2="16"/><line x1="20" y1="12" x2="20" y2="3"/><line x1="1" y1="14" x2="7" y2="14"/><line x1="9" y1="8" x2="15" y2="8"/><line x1="17" y1="16" x2="23" y2="16"/>')
icon_rocket    <- function() icon_svg('<path d="M4.5 16.5c-1.5 1.26-2 5-2 5s3.74-.5 5-2c.71-.84.7-2.13-.09-2.91a2.18 2.18 0 0 0-2.91-.09z"/><path d="M12 15l-3-3a22 22 0 0 1 2-3.95A12.88 12.88 0 0 1 22 2c0 2.72-.78 7.5-6 11a22.35 22.35 0 0 1-4 2z"/><path d="M9 12H4s.55-3.03 2-4c1.62-1.08 5 0 5 0"/><path d="M12 15v5s3.03-.55 4-2c1.08-1.62 0-5 0-5"/>')
icon_bar_chart <- function() icon_svg('<line x1="12" y1="20" x2="12" y2="10"/><line x1="18" y1="20" x2="18" y2="4"/><line x1="6" y1="20" x2="6" y2="16"/>')
icon_list      <- function() icon_svg('<line x1="8" y1="6" x2="21" y2="6"/><line x1="8" y1="12" x2="21" y2="12"/><line x1="8" y1="18" x2="21" y2="18"/><line x1="3" y1="6" x2="3.01" y2="6"/><line x1="3" y1="12" x2="3.01" y2="12"/><line x1="3" y1="18" x2="3.01" y2="18"/>')
icon_file_text <- function() icon_svg('<path d="M14 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8z"/><polyline points="14 2 14 8 20 8"/><line x1="16" y1="13" x2="8" y2="13"/><line x1="16" y1="17" x2="8" y2="17"/><polyline points="10 9 9 9 8 9"/>')
icon_globe     <- function() icon_svg('<circle cx="12" cy="12" r="10"/><line x1="2" y1="12" x2="22" y2="12"/><path d="M12 2a15.3 15.3 0 0 1 4 10 15.3 15.3 0 0 1-4 10 15.3 15.3 0 0 1-4-10 15.3 15.3 0 0 1 4-10z"/>')

# ---- UI helpers -----------------------------------------------------------

step_card <- function(number, icon, title, ..., meta = NULL) {
  div(class = "step-card",
      div(class = "step-card__head",
          div(class = "step-card__num", as.character(number)),
          icon,
          h2(class = "step-card__title", title),
          if (!is.null(meta)) div(class = "step-card__meta", meta)
      ),
      div(class = "step-card__body", ...)
  )
}

ref_month_card <- function(number, input_id, auto_detected = FALSE) {
  step_card(
    number, icon_calendar(), "Reference month",
    if (auto_detected) {
      tagList(
        p(class = "hint",
          "Auto-detected from the database. Edit the value if you need to override it."),
        uiOutput(input_id)
      )
    } else {
      tagList(
        p(class = "hint",
          "Type the publication month (e.g. March 2026). Used for ONS download links."),
        textInput(input_id, label = NULL,
                  placeholder = "e.g. March 2026", width = "320px")
      )
    }
  )
}

contacts_card <- function(number, input_id) {
  step_card(
    number, icon_users(), "Internal contacts",
    p(class = "hint",
      "Appears on the briefing under OFFICIAL-SENSITIVE as the contact for external lines."),
    div(class = "inline-field",
        span(class = "inline-field__label",
             "OFFICIAL-SENSITIVE – Internal Briefing – For external lines please contact"),
        textInput(input_id, label = NULL, value = "",
                  placeholder = "e.g. John Smith and Jane Doe",
                  width = "320px")
    )
  )
}

upload_card <- function(number) {
  step_card(
    number, icon_upload(), "Upload ONS spreadsheets",
    p(class = "hint",
      "Click a grey tag to open the ONS download page. OECD data is fetched automatically."),
    uiOutput("oecd_auto_status"),
    uiOutput("upload_status"),
    div(class = "govuk-form-group", style = "margin-top: 14px;",
        fileInput("upload_files", "Upload files",
                  accept = c(".xlsx", ".csv"),
                  multiple = TRUE, width = "100%"),
        p(class = "hint hint--sm",
          "Drag files into the upload area or click to browse. Auto-detected by name: A01, HR1, X09, RTISA, CLA01, X02, OECD.")
    )
  )
}

auto_source_card <- function(number) {
  step_card(
    number, icon_database(), "Data source",
    p(class = "hint",
      "Reading directly from the live database — no upload needed. OECD data is fetched automatically."),
    uiOutput("oecd_auto_status")
  )
}

periods_card <- function(number, vac_output_id, pay_output_id) {
  step_card(
    number, icon_sliders(), "Select reporting periods",
    p(class = "hint",
      "Choose whether each series shows its aligned or latest period."),
    div(class = "period-grid",
        div(class = "period-block",
            tags$label(class = "govuk-label", "Vacancies"),
            uiOutput(vac_output_id)
        ),
        div(class = "period-block",
            tags$label(class = "govuk-label", "Payroll employees"),
            uiOutput(pay_output_id)
        )
    )
  )
}

actions_card <- function(number, previews, downloads) {
  step_card(
    number, icon_rocket(), "Generate the briefing",
    p(class = "hint",
      "Previews appear in the panel below — click a button to render it."),
    h3(class = "govuk-label", style = "font-size:13px; text-transform:uppercase; letter-spacing:0.08em; color:var(--text-subtle); margin-bottom:10px;", "Preview"),
    div(class = "btn-group-row",
        actionButton(previews$dashboard, tagList(icon_bar_chart(), "Dashboard"),
                     class = "govuk-button govuk-button--blue"),
        actionButton(previews$topten, tagList(icon_list(), "Top ten"),
                     class = "govuk-button govuk-button--blue"),
        actionButton(previews$summary, tagList(icon_file_text(), "Summary"),
                     class = "govuk-button govuk-button--blue"),
        actionButton(previews$oecd, tagList(icon_globe(), "OECD"),
                     class = "govuk-button govuk-button--blue")
    ),
    tags$hr(class = "govuk-section-break"),
    h3(class = "govuk-label", style = "font-size:13px; text-transform:uppercase; letter-spacing:0.08em; color:var(--text-subtle); margin-bottom:10px;", "Download"),
    div(class = "btn-group-row",
        downloadButton(downloads$word,  "Download Word",
                       class = "govuk-button"),
        downloadButton(downloads$excel, "Download Excel",
                       class = "govuk-button govuk-button--secondary")
    )
  )
}

preview_card <- function(anchor, icon, title, output_id, scroll = FALSE, empty_hint = NULL) {
  body_class <- if (scroll) "preview-card__body preview-card__body--scroll"
                else "preview-card__body"
  if (is.null(empty_hint)) empty_hint <- "Click the corresponding button above to generate this preview."
  div(id = paste0("card-", anchor), class = "preview-card",
      div(class = "preview-card__head",
          div(class = "preview-card__icon", icon),
          h3(class = "preview-card__title", title)
      ),
      div(class = body_class,
          div(id = output_id,
              class = "shiny-html-output preview-pane",
              `data-empty` = empty_hint)
      )
  )
}

# ---- UI -------------------------------------------------------------------

ui <- tagList(
  tags$head(
    tags$title("Labour Market Statistical Briefing"),
    tags$meta(charset = "utf-8"),
    tags$meta(name = "viewport",
              content = "width=device-width, initial-scale=1"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com",
              crossorigin = NA),
    tags$link(rel = "stylesheet",
              href = paste0(
                "https://fonts.googleapis.com/css2?",
                "family=Inter:wght@400;500;600;700;800&display=swap")),
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(src = "app.js", defer = NA)
  ),

  # Header --------------------------------------------------------------
  tags$header(class = "gov-header", role = "banner",
    div(class = "gov-header__inner",
        tags$a(href = "#", class = "gov-header__crown", "GOV.UK"),
        tags$span(class = "gov-header__divider"),
        tags$span(class = "gov-header__service",
                  "Labour Market Statistical Briefing")
    )
  ),

  # Phase banner --------------------------------------------------------
  div(class = "phase-banner",
    div(class = "phase-banner__inner",
        span(class = "govuk-tag", "BETA"),
        span("This is a new service — ",
             tags$a(href = "#", "help us improve it"), ".")
    )
  ),

  # Main ---------------------------------------------------------------
  tags$main(role = "main",

    # Hero
    div(class = "hero",
      div(class = "container",
        span(class = "hero__eyebrow",
             span(class = "hero__eyebrow-dot"),
             "Department for Business and Trade"),
        h1(class = "hero__title",
           "Labour Market Statistical Briefing"),
        p(class = "hero__subtitle",
          "Generate the monthly briefing from an ONS Excel upload or directly from the database. ",
          "Follow the numbered steps, preview below, and export to Word or Excel.")
      )
    ),

    # Configuration + previews
    div(class = "container",
      div(class = "mode-switch",
        tabsetPanel(
          id = "mode_tabs", type = "pills", selected = "manual",

          # Manual ---------------------------------------------------
          tabPanel(
            "Manual (Excel upload)",
            value = "manual",
            div(style = "margin-top: 18px;",
              ref_month_card(1, "ref_month_input", auto_detected = FALSE),
              contacts_card(2, "contact_names"),
              upload_card(3),
              periods_card(4,
                           vac_output_id = "manual_vac_period_buttons",
                           pay_output_id = "manual_pay_period_buttons"),
              actions_card(5,
                           previews = list(
                             dashboard = "manual_preview_dashboard",
                             topten    = "manual_preview_topten",
                             summary   = "manual_preview_summary",
                             oecd      = "manual_preview_oecd"
                           ),
                           downloads = list(
                             word  = "manual_download_word",
                             excel = "manual_download_excel"
                           ))
            )
          ),

          # Automatic ------------------------------------------------
          tabPanel(
            "Automatic (database)",
            value = "automatic",
            div(style = "margin-top: 18px;",
              ref_month_card(1, "month_status", auto_detected = TRUE),
              contacts_card(2, "auto_contact_names"),
              auto_source_card(3),
              periods_card(4,
                           vac_output_id = "auto_vac_period_buttons",
                           pay_output_id = "auto_pay_period_buttons"),
              actions_card(5,
                           previews = list(
                             dashboard = "preview_dashboard",
                             topten    = "preview_topten",
                             summary   = "auto_preview_summary",
                             oecd      = "auto_preview_oecd"
                           ),
                           downloads = list(
                             word  = "download_word",
                             excel = "download_excel"
                           ))
            )
          )
        )
      ),

      # Previews section ------------------------------------------------
      tags$section(class = "preview-section", id = "previews",
        div(class = "preview-section__head",
          h2(class = "preview-section__title", "Live preview"),
          span(class = "preview-section__sub",
               "Each preview populates when you click its button above.")
        ),
        preview_card("dashboard", icon_bar_chart(), "Dashboard",
                     output_id = "dashboard_preview", scroll = TRUE,
                     empty_hint = "Click 'Dashboard' above to render the monthly dashboard here."),
        preview_card("topten", icon_list(), "Top ten statistics",
                     output_id = "topten_preview", scroll = FALSE,
                     empty_hint = "Click 'Top ten' above to render the ranked statistics here."),
        preview_card("summary", icon_file_text(), "Summary",
                     output_id = "summary_preview", scroll = TRUE,
                     empty_hint = "Click 'Summary' above to render the briefing summary here."),
        preview_card("oecd", icon_globe(), "OECD international comparisons",
                     output_id = "oecd_preview", scroll = TRUE,
                     empty_hint = "Click 'OECD' above to fetch and render international comparisons.")
      )
    )
  ),

  # Footer --------------------------------------------------------------
  tags$footer(class = "gov-footer", role = "contentinfo",
    div(class = "gov-footer__inner",
        span("Labour Market Statistics Brief Generator"),
        span("Department for Business and Trade")
    )
  )
)

server <- function(input, output, session) {
  
  # script and template paths
  config_path       <- "utils/config.R"
  calculations_path <- "utils/calculations.R"
  excel_calc_path   <- "utils/calculations_from_excel.R"
  word_script_path  <- "utils/word_output.R"
  excel_script_path <- "sheets/excel_audit_workbook.R"
  summary_path      <- "sheets/summary.R"
  top_ten_path      <- "sheets/top_ten_stats.R"
  template_path     <- "utils/ManualDB.docx"
  
  # a01 is the minimum required upload
  has_uploads <- function() {
    !is.null(uploaded_files$a01)
  }
  
  has_any_upload <- function() {
    !is.null(uploaded_files$a01) || !is.null(uploaded_files$hr1) ||
      !is.null(uploaded_files$x09) || !is.null(uploaded_files$rtisa) ||
      !is.null(uploaded_files$cla01) || !is.null(uploaded_files$x02) ||
      !is.null(uploaded_files$oecd_unemp)
  }
  
  dashboard_data <- reactiveVal(NULL)
  topten_data <- reactiveVal(NULL)
  
  # uploaded file paths, null means not yet uploaded
  uploaded_files <- reactiveValues(
    a01 = NULL,
    hr1 = NULL,
    x09 = NULL,
    rtisa = NULL,
    cla01 = NULL,
    x02 = NULL,
    oecd_unemp = NULL,
    oecd_emp = NULL,
    oecd_inact = NULL
  )
  
  # oecd data auto-fetched from the oecd.* postgres tables (same source
  # auto mode uses - see .fetch_oecd_table in the auto preview block).
  # uploaded files still take precedence; see .oecd_source() resolver.
  oecd_auto <- reactiveValues(
    unemp_df = NULL,
    emp_df = NULL,
    inact_df = NULL,
    fetched_at = NULL,
    failed_any = FALSE
  )
  
  # resolves a user-uploaded override path, else a pre-fetched data.frame
  # (country/period/value). Downstream handlers accept either format.
  .oecd_source <- function(metric) {
    uploaded <- switch(metric,
                       unemp = uploaded_files$oecd_unemp,
                       emp   = uploaded_files$oecd_emp,
                       inact = uploaded_files$oecd_inact,
                       NULL)
    if (!is.null(uploaded)) return(uploaded)
    switch(metric,
           unemp = oecd_auto$unemp_df,
           emp   = oecd_auto$emp_df,
           inact = oecd_auto$inact_df,
           NULL)
  }
  
  # warn if uploaded file doesn't have expected sheets
  .validate_excel <- function(path, expected_sheets, file_label) {
    sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
    missing <- setdiff(expected_sheets, sheets)
    if (length(missing) > 0) {
      showNotification(
        paste0("This doesn't look like a ", file_label, " file. Missing sheets: ",
               paste(missing, collapse = ", ")),
        type = "warning", duration = 10
      )
    }
  }
  
  # detect file type from filename or sheet contents
  .detect_file_type <- function(name, path) {
    nm <- tolower(name)
    if (grepl("cla01", nm)) return("cla01")
    if (grepl("rtisa", nm)) return("rtisa")
    if (grepl("oecd", nm)) return(.detect_oecd_type(nm, path))
    if (grepl("a01", nm)) return("a01")
    if (grepl("hr1", nm)) return("hr1")
    if (grepl("x09", nm)) return("x09")
    if (grepl("x02", nm)) return("x02")
    sheets <- tryCatch(tolower(readxl::excel_sheets(path)), error = function(e) character(0))
    if (any(sheets %in% c("1", "10", "13", "15", "19"))) return("a01")
    if (any(sheets %in% c("1a"))) return("hr1")
    if (any(grepl("awe real_cpi", sheets))) return("x09")
    if (any(grepl("payrolled employees", sheets))) return("rtisa")
    if (any(grepl("claimant", sheets)) || any(grepl("people sa", sheets))) return("cla01")
    if (any(grepl("labour market flows", sheets))) return("x02")
    # last resort: check contents for oecd files with non-standard names
    oecd_result <- .detect_oecd_metric_from_content(path)
    if (!is.null(oecd_result)) return(oecd_result)
    NULL
  }
  
  # oecd downloads often have identical filenames, so check content to distinguish
  .detect_oecd_metric_from_content <- function(path) {
    tryCatch({
      ext <- tolower(tools::file_ext(path))
      if (ext %in% c("xlsx", "xls")) {
        sheets <- readxl::excel_sheets(path)
        tbl_sheet <- if ("Table" %in% sheets) "Table" else NULL
        if (!is.null(tbl_sheet)) {
          tbl <- suppressMessages(readxl::read_excel(path, sheet = tbl_sheet,
                                                     col_names = FALSE, n_max = 10))
          all_text <- tolower(paste(unlist(tbl), collapse = " "))
          if (grepl("unemployment", all_text)) return("oecd_unemp")
          if (grepl("inactivity", all_text))   return("oecd_inact")
          if (grepl("employment", all_text))   return("oecd_emp")
        }
        # try sdmx measure column
        check_sheet <- if (length(sheets) > 0) sheets[1] else NULL
        if (!is.null(check_sheet)) {
          raw <- suppressMessages(readxl::read_excel(path, sheet = check_sheet, n_max = 5))
          measure_cols <- intersect(c("MEASURE", "Measure"), names(raw))
          if (length(measure_cols) > 0) {
            vals <- tolower(paste(unique(unlist(raw[measure_cols])), collapse = " "))
            if (grepl("une", vals))          return("oecd_unemp")
            if (grepl("inact|olf", vals))    return("oecd_inact")
            if (grepl("emp_wap|emp", vals))  return("oecd_emp")
          }
        }
      } else if (ext == "csv") {
        raw <- read.csv(path, nrows = 50, stringsAsFactors = FALSE)
        # check both code and label measure columns for SDMX detection
        measure_cols <- intersect(c("MEASURE", "Measure"), names(raw))
        if (length(measure_cols) > 0) {
          vals <- tolower(paste(unique(unlist(raw[measure_cols])), collapse = " "))
          if (grepl("une", vals))          return("oecd_unemp")
          if (grepl("inact|olf", vals))    return("oecd_inact")
          if (grepl("emp_wap|emp", vals))  return("oecd_emp")
        }
        all_text <- tolower(paste(c(names(raw), unlist(raw[1:min(5, nrow(raw)), ])), collapse = " "))
        if (grepl("unemployment", all_text)) return("oecd_unemp")
        if (grepl("inactivity", all_text))   return("oecd_inact")
        if (grepl("employment", all_text))   return("oecd_emp")
      }
      NULL
    }, error = function(e) NULL)
  }
  
  # oecd sub-type: filename first, then content
  .detect_oecd_type <- function(nm, path = NULL) {
    if (grepl("unemp", nm))                      return("oecd_unemp")
    if (grepl("emp", nm) && !grepl("unemp", nm)) return("oecd_emp")
    if (grepl("inact", nm))                      return("oecd_inact")
    if (!is.null(path)) {
      result <- .detect_oecd_metric_from_content(path)
      if (!is.null(result)) return(result)
    }
    NULL
  }
  
  # handle file uploads
  observeEvent(input$upload_files, {
    files <- input$upload_files
    if (is.null(files)) return()
    
    detected_types <- character(0)
    
    for (i in seq_len(nrow(files))) {
      ftype <- .detect_file_type(files$name[i], files$datapath[i])
      if (is.null(ftype)) {
        showNotification(
          paste0("Could not identify file: ", files$name[i],
                 ". OECD files are auto-detected by content; other files need ",
                 "recognisable names (A01, HR1, X09, RTISA)."),
          type = "warning", duration = 10
        )
        next
      }
      
      # store by type
      if (ftype == "a01") {
        .validate_excel(files$datapath[i], c("1", "10", "13", "15", "19"), "A01")
        uploaded_files$a01 <- files$datapath[i]
        # try to detect reference month from a01
        tryCatch({
          if (!exists(".detect_manual_month_from_a01", inherits = TRUE)) {
            source("utils/calculations_from_excel.R", local = FALSE)
          }
          detected <- .detect_manual_month_from_a01(files$datapath[i])
          if (!is.null(detected)) .update_ref_month(detected)
        }, error = function(e) NULL)
      } else if (ftype == "hr1") {
        .validate_excel(files$datapath[i], c("1a"), "HR1")
        uploaded_files$hr1 <- files$datapath[i]
      } else if (ftype == "x09") {
        .validate_excel(files$datapath[i], c("AWE Real_CPI"), "X09")
        uploaded_files$x09 <- files$datapath[i]
      } else if (ftype == "rtisa") {
        .validate_excel(files$datapath[i], c("1. Payrolled employees (UK)", "23. Employees (Industry)"), "RTISA")
        uploaded_files$rtisa <- files$datapath[i]
      } else if (ftype == "cla01") {
        uploaded_files$cla01 <- files$datapath[i]
      } else if (ftype == "x02") {
        uploaded_files$x02 <- files$datapath[i]
      } else if (ftype == "oecd_unemp") {
        uploaded_files$oecd_unemp <- files$datapath[i]
      } else if (ftype == "oecd_emp") {
        uploaded_files$oecd_emp <- files$datapath[i]
      } else if (ftype == "oecd_inact") {
        uploaded_files$oecd_inact <- files$datapath[i]
      }
      
      .oecd_friendly <- c(oecd_unemp = "OECD Unemployment Rate",
                          oecd_emp = "OECD Employment Rate",
                          oecd_inact = "OECD Inactivity Rate")
      display <- if (ftype %in% names(.oecd_friendly)) .oecd_friendly[[ftype]] else toupper(ftype)
      detected_types <- c(detected_types, display)
    }
    
    if (length(detected_types) > 0) {
      showNotification(
        paste0("Detected: ", paste(detected_types, collapse = ", ")),
        type = "message", duration = 5
      )
    }
  })
  
  # auto-fetch oecd from the postgres oecd.* tables once on session start.
  # This is the same data source the Automatic tab uses, so as long as the
  # DB is reachable the fetch cannot fail (no external HTTP dependency).
  observe({
    if (!is.null(oecd_auto$fetched_at)) return()  # already attempted
    if (!exists("fetch_oecd_from_db", inherits = TRUE)) {
      source("utils/helpers.R", local = FALSE)
    }
    withProgress(message = "Fetching OECD data from database\u2026", value = 0.1, {
      res <- tryCatch(fetch_oecd_from_db(verbose = TRUE),
                      error = function(e) list(unemp = NULL, emp = NULL, inact = NULL))
      incProgress(0.9, detail = "done")
      oecd_auto$unemp_df <- res$unemp
      oecd_auto$emp_df   <- res$emp
      oecd_auto$inact_df <- res$inact
    })
    oecd_auto$fetched_at <- Sys.time()
    oecd_auto$failed_any <- is.null(oecd_auto$unemp_df) ||
      is.null(oecd_auto$emp_df)   ||
      is.null(oecd_auto$inact_df)
  })
  
  # status banner: green tick with timestamp if ok, amber warning on partial/total failure
  output$oecd_auto_status <- renderUI({
    ts <- oecd_auto$fetched_at
    if (is.null(ts)) {
      return(div(class = "govuk-hint", style = "font-size: 16px;",
                 "\u23F3 Fetching OECD data\u2026"))
    }
    stamp <- format(ts, "%H:%M")
    if (isTRUE(oecd_auto$failed_any)) {
      div(class = "govuk-inset-text", style = "border-left-color: #f47738; padding: 10px 14px; margin: 14px 0;",
          tags$strong("OECD auto-fetch failed."),
          " Upload the 3 OECD CSVs manually to override.")
    } else {
      div(class = "govuk-inset-text", style = "border-left-color: #00703c; padding: 10px 14px; margin: 14px 0;",
          tags$strong("\u2713 OECD data auto-fetched"),
          paste0(" at ", stamp, " \u2014 upload a CSV only to override."))
    }
  })
  
  output$upload_status <- renderUI({
    all_files <- list(
      A01 = uploaded_files$a01, HR1 = uploaded_files$hr1,
      RTISA = uploaded_files$rtisa, X09 = uploaded_files$x09,
      CLA01 = uploaded_files$cla01, X02 = uploaded_files$x02,
      `OECD UE` = uploaded_files$oecd_unemp,
      `OECD Emp` = uploaded_files$oecd_emp,
      `OECD Inact` = uploaded_files$oecd_inact
    )
    # landing pages for grey tags (users browse + download manually)
    landing <- c(
      A01   = "https://www.ons.gov.uk/employmentandlabourmarket/peopleinwork/employmentandemployeetypes/datasets/summaryoflabourmarketstatistics",
      HR1   = "https://www.ons.gov.uk/employmentandlabourmarket/peopleinwork/employmentandemployeetypes/datasets/hr1potentialredundancies",
      X09   = "https://www.ons.gov.uk/employmentandlabourmarket/peopleinwork/earningsandworkinghours/datasets/x09realaverageweeklyearningsusingconsumerpriceinflationseasonallyadjusted",
      RTISA = "https://www.ons.gov.uk/employmentandlabourmarket/peopleinwork/earningsandworkinghours/datasets/realtimeinformationstatisticsreferencetableseasonallyadjusted",
      CLA01 = "https://www.ons.gov.uk/employmentandlabourmarket/peoplenotinwork/outofworkbenefits/datasets/claimantcountcla01",
      X02   = "https://www.ons.gov.uk/employmentandlabourmarket/peopleinwork/employmentandemployeetypes/datasets/labourforcesurveyflowsestimatesx02",
      OECD_UE    = "https://data-explorer.oecd.org/vis?fs[0]=Topic%2C1%7CEmployment%23JOB%23%7CUnemployment%20indicators%23JOB_UNEMP%23&fs[1]=Frequency%20of%20observation%2C0%7CQuarterly%23Q%23&fs[2]=Measure%2C0%7CUnemployment%23UNE%23&fs[3]=Measure%2C0%7CUnemployment%20rate%23UNE_LF%23&pg=0&fc=Measure&snb=1&vw=tb&df[ds]=dsDisseminateFinalDMZ&df[id]=DSD_LFS%40DF_IALFS_INDIC&df[ag]=OECD.SDD.TPS&df[vs]=1.0&dq=EA20%2BUSA%2BGBR%2BESP%2BJPN%2BITA%2BDEU%2BFRA%2BCAN.UNE_LF.PT_LF_SUB..Y._T.Y_GE15..Q&pd=2024-Q1%2C&to[TIME_PERIOD]=false",
      OECD_EMP   = "https://data-explorer.oecd.org/vis?fs[0]=Topic%2C1%7CEmployment%23JOB%23%7CUnemployment%20indicators%23JOB_UNEMP%23&fs[1]=Frequency%20of%20observation%2C0%7CQuarterly%23Q%23&fs[2]=Measure%2C0%7CUnemployment%23UNE%23&fs[3]=Measure%2C0%7CUnemployment%20rate%23UNE_LF%23&pg=0&fc=Measure&snb=1&vw=tb&df[ds]=dsDisseminateFinalDMZ&df[id]=DSD_LFS%40DF_IALFS_INDIC&df[ag]=OECD.SDD.TPS&df[vs]=1.0&dq=EA20%2BUSA%2BGBR%2BESP%2BJPN%2BITA%2BDEU%2BFRA%2BCAN.EMP_WAP.PT_WAP_SUB..Y._T.Y15T64..Q&pd=2024-Q1%2C&to[TIME_PERIOD]=false",
      OECD_INACT = "https://data-explorer.oecd.org/vis?fs[0]=Topic%2C1%7CEmployment%23JOB%23%7CUnemployment%20indicators%23JOB_UNEMP%23&fs[1]=Frequency%20of%20observation%2C0%7CQuarterly%23Q%23&fs[2]=Measure%2C0%7CUnemployment%23UNE%23&fs[3]=Measure%2C0%7CUnemployment%20rate%23UNE_LF%23&pg=0&fc=Measure&snb=1&vw=tb&df[ds]=dsDisseminateFinalDMZ&df[id]=DSD_LFS%40DF_IALFS_INDIC&df[ag]=OECD.SDD.TPS&df[vs]=1.0&dq=EA20%2BUSA%2BGBR%2BESP%2BJPN%2BITA%2BDEU%2BFRA%2BCAN.OLF_WAP.PT_WAP_SUB..Y._T.Y15T64..Q&pd=2024-Q1%2C&to[TIME_PERIOD]=false"
    )
    # map display names to url keys
    url_key_map <- c(A01 = "A01", HR1 = "HR1", RTISA = "RTISA", X09 = "X09",
                     CLA01 = "CLA01", X02 = "X02",
                     `OECD UE` = "OECD_UE", `OECD Emp` = "OECD_EMP", `OECD Inact` = "OECD_INACT")
    # metric key for oecd auto-fetch lookup
    oecd_metric_map <- c(`OECD UE` = "unemp", `OECD Emp` = "emp", `OECD Inact` = "inact")
    file_tags <- lapply(names(all_files), function(nm) {
      url_key <- url_key_map[[nm]]
      metric <- oecd_metric_map[nm]
      if (!is.null(all_files[[nm]])) {
        # manual override uploaded
        span(class = "govuk-tag govuk-tag--green",
             paste0(nm, " \u2713"))
      } else if (!is.na(metric)) {
        # oecd tag: auto-fetched (blue) or failed fallback (orange), always linked to landing page
        auto_df <- switch(metric,
                          unemp = oecd_auto$unemp_df,
                          emp   = oecd_auto$emp_df,
                          inact = oecd_auto$inact_df, NULL)
        tag_cls <- if (!is.null(auto_df)) "govuk-tag govuk-tag--blue" else "govuk-tag govuk-tag--orange"
        label <- if (!is.null(auto_df)) paste0(nm, " \u2014 Auto") else paste0(nm, " \u2014 Fetch failed")
        tags$a(href = landing[[url_key]], target = "_blank",
               style = "text-decoration: none;",
               span(class = tag_cls, style = "cursor: pointer;", label))
      } else if (!is.null(url_key) && url_key %in% names(landing)) {
        tags$a(href = landing[[url_key]], target = "_blank",
               style = "text-decoration: none;",
               span(class = "govuk-tag govuk-tag--grey", style = "cursor: pointer;", nm))
      } else {
        span(class = "govuk-tag govuk-tag--grey", nm)
      }
    })
    mm <- reference_manual_month()
    month_line <- if (!is.null(mm) && nzchar(mm) && !is.null(uploaded_files$a01)) {
      div(style = "margin-top: 10px; font-weight: 600;",
          paste0("Reference month: ", manual_month_to_display(mm)))
    }
    div(div(class = "file-tag-row", tagList(file_tags)), month_line)
  })
  
  # detect vacancies periods from a01
  observeEvent(uploaded_files$a01, {
    path <- uploaded_files$a01
    if (is.null(path)) return()
    
    tryCatch({
      mm <- reference_manual_month()
      if (is.null(mm) || !nzchar(mm)) return()
      
      mm_mon3 <- substr(gsub("[^a-z]", "", mm), 1, 3)
      mm_yr   <- as.integer(substr(gsub("[^0-9]", "", mm), 1, 4))
      mm_m    <- match(mm_mon3, tolower(month.abb))
      mm_date <- as.Date(sprintf("%04d-%02d-01", mm_yr, mm_m))
      lfs_end <- add_months(mm_date, -2)
      
      tbl_19 <- readxl::read_excel(path, sheet = "19", col_names = FALSE, .name_repair = "minimal")
      periods <- trimws(as.character(tbl_19[[1]]))
      # parse "Mmm-Mmm YYYY" labels to end dates
      parsed <- vapply(periods, function(x) {
        m <- regmatches(x, gregexpr("[A-Za-z]{3}", x))[[1]]
        y <- regmatches(x, gregexpr("[0-9]{4}", x))[[1]]
        if (length(m) >= 2 && length(y) >= 1) {
          month_map <- c(jan=1,feb=2,mar=3,apr=4,may=5,jun=6,jul=7,aug=8,sep=9,oct=10,nov=11,dec=12)
          em <- month_map[tolower(m[2])]
          if (!is.na(em)) return(as.numeric(as.Date(sprintf("%s-%02d-01", y[1], em))))
        }
        NA_real_
      }, numeric(1))
      
      ok <- !is.na(parsed) & !is.na(suppressWarnings(as.numeric(tbl_19[[3]])))
      if (!any(ok)) return()
      
      ends <- as.Date(parsed[ok], origin = "1970-01-01")
      end_latest <- max(ends)
      aligned_candidates <- ends[ends <= lfs_end]
      end_aligned <- if (length(aligned_candidates) > 0) max(aligned_candidates) else end_latest
      
      make_label <- function(end_d) {
        start_d <- add_months(end_d, -2)
        paste0(format(start_d, "%b"), "-", format(end_d, "%b"), " ", format(end_d, "%Y"))
      }
      
      lab_aligned <- make_label(end_aligned)
      lab_latest  <- make_label(end_latest)
      
      manual_period_labels$vac_aligned <- lab_aligned
      manual_period_labels$vac_latest  <- lab_latest
    }, error = function(e) NULL)
  })
  
  # detect payroll periods from rtisa
  observeEvent(uploaded_files$rtisa, {
    path <- uploaded_files$rtisa
    if (is.null(path)) return()
    
    tryCatch({
      mm <- reference_manual_month()
      if (is.null(mm) || !nzchar(mm)) return()
      
      mm_mon3 <- substr(gsub("[^a-z]", "", mm), 1, 3)
      mm_yr   <- as.integer(substr(gsub("[^0-9]", "", mm), 1, 4))
      mm_m    <- match(mm_mon3, tolower(month.abb))
      mm_date <- as.Date(sprintf("%04d-%02d-01", mm_yr, mm_m))
      lfs_end <- add_months(mm_date, -2)
      
      rtisa_pay <- readxl::read_excel(path, sheet = "1. Payrolled employees (UK)", col_names = FALSE, .name_repair = "minimal")
      text_col <- trimws(as.character(rtisa_pay[[1]]))
      parsed <- suppressWarnings(lubridate::parse_date_time(text_col, orders = c("B Y", "bY", "BY")))
      months_parsed <- lubridate::floor_date(as.Date(parsed), "month")
      vals <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(rtisa_pay[[2]]))))
      
      ok <- !is.na(months_parsed) & !is.na(vals)
      if (!any(ok)) return()
      
      avail <- months_parsed[ok]
      end_latest <- max(avail)
      aligned_candidates <- avail[avail <= lfs_end]
      end_aligned <- if (length(aligned_candidates) > 0) max(aligned_candidates) else end_latest
      
      make_label <- function(end_d) {
        start_d <- add_months(end_d, -2)
        paste0(format(start_d, "%b"), "-", format(end_d, "%b"), " ", format(end_d, "%Y"))
      }
      
      lab_aligned <- make_label(end_aligned)
      lab_latest  <- make_label(end_latest)
      
      manual_period_labels$pay_aligned <- lab_aligned
      manual_period_labels$pay_latest  <- lab_latest
    }, error = function(e) NULL)
  })
  
  reference_manual_month <- reactiveVal(NULL)
  manual_period_labels <- reactiveValues(
    vac_aligned = NULL, vac_latest = NULL,
    pay_aligned = NULL, pay_latest = NULL
  )
  selected_vac_period <- reactiveVal("latest")
  selected_pay_period <- reactiveVal("latest")
  period_labels <- reactiveVal(list(
    vac = list(aligned = NULL, latest = NULL),
    payroll = list(aligned = NULL, latest = NULL)
  ))
  
  # period toggle buttons
  output$manual_vac_period_buttons <- renderUI({
    aligned <- manual_period_labels$vac_aligned
    latest  <- manual_period_labels$vac_latest
    if (is.null(aligned) || !nzchar(aligned)) return(p(class = "govuk-hint", "Upload A01 first"))
    sel <- selected_vac_period()
    div(class = "period-toggle-group",
        actionButton("vac_period_aligned", aligned,
                     class = paste("govuk-button", if (sel == "aligned") "active" else "")),
        if (!identical(aligned, latest))
          actionButton("vac_period_latest", latest,
                       class = paste("govuk-button", if (sel == "latest") "active" else ""))
    )
  })
  
  output$manual_pay_period_buttons <- renderUI({
    aligned <- manual_period_labels$pay_aligned
    latest  <- manual_period_labels$pay_latest
    if (is.null(aligned) || !nzchar(aligned)) return(p(class = "govuk-hint", "Upload RTISA first"))
    sel <- selected_pay_period()
    div(class = "period-toggle-group",
        actionButton("pay_period_aligned", aligned,
                     class = paste("govuk-button", if (sel == "aligned") "active" else "")),
        if (!identical(aligned, latest))
          actionButton("pay_period_latest", latest,
                       class = paste("govuk-button", if (sel == "latest") "active" else ""))
    )
  })
  
  observeEvent(input$vac_period_aligned, { selected_vac_period("aligned") })
  observeEvent(input$vac_period_latest,  { selected_vac_period("latest") })
  observeEvent(input$pay_period_aligned, { selected_pay_period("aligned") })
  observeEvent(input$pay_period_latest,  { selected_pay_period("latest") })
  
  # auto tab period toggles
  auto_selected_vac_period <- reactiveVal("latest")
  auto_selected_pay_period <- reactiveVal("latest")
  
  output$auto_vac_period_buttons <- renderUI({
    labs <- period_labels()
    aligned <- labs$vac$aligned
    latest  <- labs$vac$latest
    if (is.null(aligned) || !nzchar(aligned)) return(p(class = "govuk-hint", "Loading periods..."))
    sel <- auto_selected_vac_period()
    div(class = "period-toggle-group",
        actionButton("auto_vac_period_aligned", aligned,
                     class = paste("govuk-button", if (sel == "aligned") "active" else "")),
        if (!identical(aligned, latest))
          actionButton("auto_vac_period_latest", latest,
                       class = paste("govuk-button", if (sel == "latest") "active" else ""))
    )
  })
  
  output$auto_pay_period_buttons <- renderUI({
    labs <- period_labels()
    aligned <- labs$payroll$aligned
    latest  <- labs$payroll$latest
    if (is.null(aligned) || !nzchar(aligned)) return(p(class = "govuk-hint", "Loading periods..."))
    sel <- auto_selected_pay_period()
    div(class = "period-toggle-group",
        actionButton("auto_pay_period_aligned", aligned,
                     class = paste("govuk-button", if (sel == "aligned") "active" else "")),
        if (!identical(aligned, latest))
          actionButton("auto_pay_period_latest", latest,
                       class = paste("govuk-button", if (sel == "latest") "active" else ""))
    )
  })
  
  observeEvent(input$auto_vac_period_aligned, { auto_selected_vac_period("aligned") })
  observeEvent(input$auto_vac_period_latest,  { auto_selected_vac_period("latest") })
  observeEvent(input$auto_pay_period_aligned, { auto_selected_pay_period("aligned") })
  observeEvent(input$auto_pay_period_latest,  { auto_selected_pay_period("latest") })
  
  .auto_selected_vac_label <- function() {
    labs <- period_labels()
    if (auto_selected_vac_period() == "latest") labs$vac$latest else labs$vac$aligned
  }
  .auto_selected_pay_label <- function() {
    labs <- period_labels()
    if (auto_selected_pay_period() == "latest") labs$payroll$latest else labs$payroll$aligned
  }
  
  # date helpers
  add_months <- function(d, n) {
    d <- as.Date(d)
    if (is.na(d)) return(as.Date(NA))
    if (n == 0) return(d)
    if (n > 0) return(as.Date(seq(d, by = "month", length.out = n + 1)[n + 1]))
    as.Date(seq(d, by = paste0(n, " months"), length.out = 2)[2])
  }
  
  parse_lfs_end <- function(label) {
    x <- trimws(as.character(label))
    month_map <- c(jan=1,feb=2,mar=3,apr=4,may=5,jun=6,jul=7,aug=8,sep=9,oct=10,nov=11,dec=12)
    months_found <- regmatches(x, gregexpr("[A-Za-z]{3}", x))[[1]]
    year_found <- regmatches(x, gregexpr("[0-9]{4}", x))[[1]]
    if (length(months_found) >= 2 && length(year_found) >= 1) {
      end_month <- month_map[tolower(months_found[2])]
      yr <- as.integer(year_found[1])
      if (!is.na(end_month) && !is.na(yr)) return(as.Date(sprintf("%04d-%02d-01", yr, end_month)))
    }
    as.Date(NA)
  }
  
  manual_month_from_date <- function(d) {
    tolower(paste0(format(d, "%b"), format(d, "%Y")))
  }
  
  manual_month_to_display <- function(mm) {
    # e.g. "dec2025" -> "December 2025"
    mm <- tolower(gsub("[[:space:]]+", "", as.character(mm)))
    mon3 <- substr(gsub("[^a-z]", "", mm), 1, 3)
    yr <- as.integer(substr(gsub("[^0-9]", "", mm), 1, 4))
    m <- match(mon3, tolower(month.abb))
    if (is.na(m) || is.na(yr)) return(mm)
    format(as.Date(sprintf("%04d-%02d-01", yr, m)), "%B %Y")
  }
  
  mode_from_choice <- function(choice, labs) {
    if (!is.null(labs$latest) && identical(choice, labs$latest)) "latest" else "aligned"
  }
  
  # parse period label to its end-month date
  .parse_period_end <- function(label) {
    if (is.null(label) || !nzchar(label)) return(NULL)
    d <- parse_lfs_end(label)
    if (is.na(d)) return(NULL)
    d
  }
  
  # selected period label from toggle buttons
  .selected_vac_label <- function() {
    if (selected_vac_period() == "latest") manual_period_labels$vac_latest
    else manual_period_labels$vac_aligned
  }
  .selected_pay_label <- function() {
    if (selected_pay_period() == "latest") manual_period_labels$pay_latest
    else manual_period_labels$pay_aligned
  }
  
  # update reference month from auto-detected value
  .update_ref_month <- function(detected_mm) {
    old_mm <- reference_manual_month()
    reference_manual_month(detected_mm)
    if (!is.null(old_mm) && nzchar(old_mm) && !identical(tolower(old_mm), tolower(detected_mm))) {
      showNotification(
        paste0("Reference month auto-detected: ", manual_month_to_display(detected_mm),
               " (from uploaded A01)"),
        type = "message", duration = 8
      )
    }
  }
  
  # auto detect ref month on startup
  session$onFlushed(function() {
    
    showModal(modalDialog(
      div(
        div(class = "loader"),
        strong("Loading…"),
        div(style = "margin-top: 8px; color: #505a5f;", "Detecting latest reference month and periods")
      ),
      footer = NULL, easyClose = FALSE
    ))
    
    mm <- NULL
    
    # try latest lfs period from db
    if (requireNamespace("DBI", quietly = TRUE) && requireNamespace("RPostgres", quietly = TRUE)) {
      conn <- NULL
      tryCatch({
        conn <- DBI::dbConnect(RPostgres::Postgres())
        res <- DBI::dbGetQuery(conn, 'SELECT DISTINCT time_period FROM "ons"."labour_market__age_group"')
        if (nrow(res) > 0) {
          ends <- as.Date(vapply(res$time_period, parse_lfs_end, as.Date(NA)), origin = "1970-01-01")
          if (any(!is.na(ends))) {
            end_latest <- max(ends, na.rm = TRUE)
            mm_date <- add_months(end_latest, 2)
            mm <- manual_month_from_date(mm_date)
          }
        }
      }, error = function(e) NULL, finally = {
        if (!is.null(conn)) try(DBI::dbDisconnect(conn), silent = TRUE)
      })
    }
    
    # fallback to config
    if (is.null(mm) && file.exists(config_path)) {
      env <- new.env()
      tryCatch({
        source(config_path, local = env)
        if (exists("manual_month", envir = env)) mm <- tolower(env$manual_month)
      }, error = function(e) NULL)
    }
    
    if (is.null(mm) || !nzchar(mm)) {
      mm <- manual_month_from_date(Sys.Date())
    }
    
    reference_manual_month(mm)
    
    # lfs end is manual_month minus 2 months
    mm_mon3 <- substr(gsub("[^a-z]", "", mm), 1, 3)
    mm_yr <- as.integer(substr(gsub("[^0-9]", "", mm), 1, 4))
    mm_m <- match(mm_mon3, tolower(month.abb))
    mm_date <- as.Date(sprintf("%04d-%02d-01", mm_yr, mm_m))
    lfs_end <- add_months(mm_date, -2)
    
    # vacancies period labels
    vac_lab_aligned <- ""
    vac_lab_latest <- ""
    if (requireNamespace("DBI", quietly = TRUE) && requireNamespace("RPostgres", quietly = TRUE)) {
      conn <- NULL
      tryCatch({
        conn <- DBI::dbConnect(RPostgres::Postgres())
        res <- DBI::dbGetQuery(conn, 'SELECT DISTINCT time_period FROM "ons"."labour_market__vacancies_business"')
        if (nrow(res) > 0) {
          ends <- as.Date(vapply(res$time_period, parse_lfs_end, as.Date(NA)), origin = "1970-01-01")
          ok <- !is.na(ends)
          if (any(ok)) {
            end_latest <- max(ends[ok], na.rm = TRUE)
            end_aligned_candidates <- ends[ok & ends <= lfs_end]
            end_aligned <- if (length(end_aligned_candidates) >= 1) max(end_aligned_candidates) else end_latest
            
            # build labels
            make_lfs_label_local <- function(end_date) {
              start_date <- add_months(end_date, -2)
              paste0(format(start_date, "%b"), "-", format(end_date, "%b"), " ", format(end_date, "%Y"))
            }
            vac_lab_aligned <- make_lfs_label_local(end_aligned)
            vac_lab_latest  <- make_lfs_label_local(end_latest)
          }
        }
      }, error = function(e) NULL, finally = {
        if (!is.null(conn)) try(DBI::dbDisconnect(conn), silent = TRUE)
      })
    }
    
    # payroll period labels
    pay_lab_aligned <- ""
    pay_lab_latest <- ""
    if (requireNamespace("DBI", quietly = TRUE) && requireNamespace("RPostgres", quietly = TRUE)) {
      conn <- NULL
      tryCatch({
        conn <- DBI::dbConnect(RPostgres::Postgres())
        res <- DBI::dbGetQuery(conn, 'SELECT DISTINCT time_period FROM "ons"."labour_market__payrolled_employees"')
        if (nrow(res) > 0) {
          months <- suppressWarnings(as.Date(paste0("01 ", res$time_period), format = "%d %B %Y"))
          ok <- !is.na(months)
          if (any(ok)) {
            end_latest <- max(months[ok], na.rm = TRUE)
            end_aligned_candidates <- months[ok & months <= lfs_end]
            end_aligned <- if (length(end_aligned_candidates) >= 1) max(end_aligned_candidates) else end_latest
            
            make_lfs_label_local <- function(end_date) {
              start_date <- add_months(end_date, -2)
              paste0(format(start_date, "%b"), "-", format(end_date, "%b"), " ", format(end_date, "%Y"))
            }
            pay_lab_aligned <- make_lfs_label_local(end_aligned)
            pay_lab_latest  <- make_lfs_label_local(end_latest)
          }
        }
      }, error = function(e) NULL, finally = {
        if (!is.null(conn)) try(DBI::dbDisconnect(conn), silent = TRUE)
      })
    }
    
    period_labels(list(
      vac = list(aligned = vac_lab_aligned, latest = vac_lab_latest),
      payroll = list(aligned = pay_lab_aligned, latest = pay_lab_latest)
    ))
    
    removeModal()
  }, once = TRUE)
  
  # reference month display (auto tab)
  output$month_status <- renderUI({
    mm <- reference_manual_month()
    if (is.null(mm) || !nzchar(mm)) {
      return(div(style = "margin-top: 10px;", div(class = "loader")))
    }
    textInput("auto_ref_month_input", label = NULL,
              value = manual_month_to_display(mm),
              placeholder = "e.g. March 2026", width = "320px")
  })
  
  # sync manual tab month input from auto-detected value
  observe({
    mm <- reference_manual_month()
    if (!is.null(mm) && nzchar(mm)) {
      display <- manual_month_to_display(mm)
      updateTextInput(session, "ref_month_input", value = display)
    }
  })
  
  # parse typed month to "mar2026" format for internal use
  .parse_month_input <- function(txt) {
    if (is.null(txt) || !nzchar(trimws(txt))) return(NULL)
    txt <- trimws(txt)
    # try "March 2026" format
    d <- suppressWarnings(as.Date(paste0("01 ", txt), format = "%d %B %Y"))
    if (!is.na(d)) return(tolower(paste0(format(d, "%b"), format(d, "%Y"))))
    # try "Mar 2026"
    d <- suppressWarnings(as.Date(paste0("01 ", txt), format = "%d %b %Y"))
    if (!is.na(d)) return(tolower(paste0(format(d, "%b"), format(d, "%Y"))))
    NULL
  }
  
  # update ref month when user types in manual tab
  observeEvent(input$ref_month_input, {
    parsed <- .parse_month_input(input$ref_month_input)
    if (!is.null(parsed)) reference_manual_month(parsed)
  }, ignoreInit = TRUE)
  
  # update ref month when user types in auto tab
  observeEvent(input$auto_ref_month_input, {
    parsed <- .parse_month_input(input$auto_ref_month_input)
    if (!is.null(parsed)) reference_manual_month(parsed)
  }, ignoreInit = TRUE)
  
  # set manual tab month if user hasn't typed yet
  observe({
    mm <- reference_manual_month()
    if (!is.null(mm) && nzchar(mm)) {
      display <- manual_month_to_display(mm)
      if (is.null(input$ref_month_input) || !nzchar(input$ref_month_input)) {
        updateTextInput(session, "ref_month_input", value = display)
      }
    }
  }) |> bindEvent(reference_manual_month(), once = TRUE)
  
  
  # preview: dashboard
  
  observeEvent(input$preview_dashboard, {
    
    withProgress(message = "loading dashboard...", value = 0, {
      
      incProgress(0.2, detail = "loading...")
      
      if (!file.exists(calculations_path)) {
        showNotification("Error: calculations.R not found", type = "error")
        return()
      }
      
      if (file.exists(config_path)) {
        source(config_path, local = FALSE)
      }
      
      mm <- reference_manual_month()
      if (!is.null(mm) && nzchar(mm)) {
        manual_month <<- tolower(mm)
      }
      
      # vacancies & payroll choices from toggle buttons
      vacancies_mode <<- auto_selected_vac_period()
      payroll_mode   <<- auto_selected_pay_period()
      
      incProgress(0.4, detail = "calculating...")
      
      tryCatch({
        source(calculations_path, local = FALSE)
      }, error = function(e) {
        showNotification(paste("Calculation error:", e$message), type = "error", duration = 5)
        return()
      })
      
      gv <- function(name) {
        if (exists(name, inherits = TRUE)) {
          val <- tryCatch(get(name, inherits = TRUE), error = function(e) NULL)
          if (is.numeric(val)) return(val)
        }
        NA_real_
      }
      
      metrics <- list(
        list(name = "Employment 16+ (000s)", cur = gv("emp16_cur") / 1000, dq = gv("emp16_dq") / 1000, dy = gv("emp16_dy") / 1000, dc = gv("emp16_dc") / 1000, de = gv("emp16_de") / 1000, invert = FALSE, type = "count"),
        list(name = "Employment rate 16-64 (%)", cur = gv("emp_rt_cur"), dq = gv("emp_rt_dq"), dy = gv("emp_rt_dy"), dc = gv("emp_rt_dc"), de = gv("emp_rt_de"), invert = FALSE, type = "rate"),
        list(name = "Unemployment 16+ (000s)", cur = gv("unemp16_cur") / 1000, dq = gv("unemp16_dq") / 1000, dy = gv("unemp16_dy") / 1000, dc = gv("unemp16_dc") / 1000, de = gv("unemp16_de") / 1000, invert = TRUE, type = "count"),
        list(name = "Unemployment rate 16+ (%)", cur = gv("unemp_rt_cur"), dq = gv("unemp_rt_dq"), dy = gv("unemp_rt_dy"), dc = gv("unemp_rt_dc"), de = gv("unemp_rt_de"), invert = TRUE, type = "rate"),
        list(name = "Inactivity 16-64 (000s)", cur = gv("inact_cur") / 1000, dq = gv("inact_dq") / 1000, dy = gv("inact_dy") / 1000, dc = gv("inact_dc") / 1000, de = gv("inact_de") / 1000, invert = TRUE, type = "count"),
        list(name = "Inactivity 50-64 (000s)", cur = gv("inact5064_cur") / 1000, dq = gv("inact5064_dq") / 1000, dy = gv("inact5064_dy") / 1000, dc = gv("inact5064_dc") / 1000, de = gv("inact5064_de") / 1000, invert = TRUE, type = "count"),
        list(name = "Inactivity rate 16-64 (%)", cur = gv("inact_rt_cur"), dq = gv("inact_rt_dq"), dy = gv("inact_rt_dy"), dc = gv("inact_rt_dc"), de = gv("inact_rt_de"), invert = TRUE, type = "rate"),
        list(name = "Inactivity rate 50-64 (%)", cur = gv("inact5064_rt_cur"), dq = gv("inact5064_rt_dq"), dy = gv("inact5064_rt_dy"), dc = gv("inact5064_rt_dc"), de = gv("inact5064_rt_de"), invert = TRUE, type = "rate"),
        list(name = "Vacancies (000s)", cur = gv("vac_cur"), dq = gv("vac_dq"), dy = gv("vac_dy"), dc = gv("vac_dc"), de = gv("vac_de"), invert = NA, type = "exempt"),
        list(name = "Payroll employees (000s)", cur = gv("payroll_cur"), dq = gv("payroll_dq"), dy = gv("payroll_dy"), dc = gv("payroll_dc"), de = gv("payroll_de"), invert = FALSE, type = "exempt"),
        list(name = "Wages total pay (%)", cur = gv("latest_wages"), dq = gv("wages_change_q"), dy = gv("wages_change_y"), dc = gv("wages_change_covid"), de = gv("wages_change_election"), invert = FALSE, type = "wages"),
        list(name = "Wages CPI-adjusted (%)", cur = gv("latest_wages_cpi"), dq = gv("wages_cpi_change_q"), dy = gv("wages_cpi_change_y"), dc = gv("wages_cpi_change_covid"), de = gv("wages_cpi_change_election"), invert = FALSE, type = "wages")
      )
      
      incProgress(0.4, detail = "done")
      
      dashboard_data(metrics)
    })
    
    showNotification("Dashboard loaded successfully!", type = "message", duration = 3)
  })
  
  # preview: top ten
  
  observeEvent(input$preview_topten, {
    
    withProgress(message = "loading top ten...", value = 0, {
      
      incProgress(0.2, detail = "loading...")
      
      if (!file.exists(calculations_path)) {
        showNotification("Error: calculations.R not found", type = "error")
        return()
      }
      
      if (!file.exists(top_ten_path)) {
        showNotification("Error: top_ten_stats.R not found", type = "error")
        return()
      }
      
      if (file.exists(config_path)) {
        source(config_path, local = FALSE)
      }
      
      mm <- reference_manual_month()
      if (!is.null(mm) && nzchar(mm)) {
        manual_month <<- tolower(mm)
      }
      
      incProgress(0.4, detail = "calculating...")
      
      tryCatch({
        source(calculations_path, local = FALSE)
      }, error = function(e) {
        showNotification(paste("Calculation error:", e$message), type = "error", duration = 5)
        return()
      })
      
      source(top_ten_path, local = FALSE)
      
      incProgress(0.4, detail = "generating...")
      
      if (exists("generate_top_ten")) {
        top10 <- tryCatch(generate_top_ten(), error = function(e) {
          showNotification(paste("Top ten generation error:", e$message), type = "error")
          NULL
        })
        if (!is.null(top10)) topten_data(top10)
      } else {
        showNotification("Error: generate_top_ten function not found", type = "error")
        return()
      }
    })
    
    showNotification("Top Ten statistics loaded successfully!", type = "message", duration = 3)
  })
  
  # auto preview: summary
  observeEvent(input$auto_preview_summary, {
    
    withProgress(message = "generating summary...", value = 0, {
      incProgress(0.2, detail = "loading...")
      
      if (file.exists(config_path)) source(config_path, local = FALSE)
      source("utils/helpers.R", local = FALSE)
      
      mm <- reference_manual_month()
      if (!is.null(mm) && nzchar(mm)) manual_month <<- tolower(mm)
      
      incProgress(0.3, detail = "calculating...")
      tryCatch({
        source(calculations_path, local = FALSE)
      }, error = function(e) {
        showNotification(paste("Calculation error:", e$message), type = "error", duration = 5)
        return()
      })
      
      incProgress(0.3, detail = "generating...")
      source(summary_path, local = FALSE)
      
      result <- tryCatch(generate_summary(), error = function(e) {
        showNotification(paste("Summary error:", e$message), type = "error")
        NULL
      })
      if (!is.null(result)) summary_data(result)
      incProgress(0.2, detail = "done")
    })
    
    showNotification("Summary generated (Database)", type = "message", duration = 3)
  })
  
  # auto preview: oecd
  observeEvent(input$auto_preview_oecd, {
    
    withProgress(message = "loading oecd data...", value = 0, {
      
      .fetch_oecd_table <- function(conn, table_name) {
        tryCatch({
          query <- sprintf(
            'SELECT ref_area, time_period, obs_value FROM "oecd"."%s" WHERE ref_area IN (\'GBR\',\'USA\',\'FRA\',\'DEU\',\'ITA\',\'ESP\',\'CAN\',\'JPN\',\'EA20\') ORDER BY ref_area, time_period DESC',
            table_name
          )
          raw <- DBI::dbGetQuery(conn, query)
          if (nrow(raw) == 0) return(NULL)
          # skip NA values then pick latest row per country
          raw <- raw[!is.na(raw$obs_value) & nzchar(raw$obs_value), , drop = FALSE]
          raw <- raw[!duplicated(raw$ref_area), , drop = FALSE]
          country_map <- c(GBR = "United Kingdom", USA = "United States", FRA = "France",
                           DEU = "Germany", ITA = "Italy", ESP = "Spain",
                           CAN = "Canada", JPN = "Japan", EA20 = "Euro area")
          raw$country <- country_map[raw$ref_area]
          raw$value <- as.numeric(raw$obs_value)
          raw$period <- raw$time_period
          raw[!is.na(raw$country), c("country", "period", "value"), drop = FALSE]
        }, error = function(e) NULL)
      }
      
      incProgress(0.2, detail = "loading...")
      
      conn <- NULL
      unemp_data <- NULL; emp_data <- NULL; inact_data <- NULL
      tryCatch({
        conn <- DBI::dbConnect(RPostgres::Postgres())
        
        incProgress(0.5, detail = "generating...")
        unemp_data <- .fetch_oecd_table(conn, "labour_statistics__unemployment_rate")
        emp_data <- .fetch_oecd_table(conn, "labour_statistics__employment_rate")
        inact_data <- .fetch_oecd_table(conn, "labour_statistics__inactivity_rate")
      }, error = function(e) {
        showNotification(paste("OECD DB error:", e$message), type = "error", duration = 5)
      }, finally = {
        if (!is.null(conn)) try(DBI::dbDisconnect(conn), silent = TRUE)
      })
      
      if (is.null(unemp_data) && is.null(emp_data) && is.null(inact_data)) {
        showNotification("No OECD data found in database", type = "warning")
        return()
      }
      
      preview <- .build_oecd_preview(unemp_data, emp_data, inact_data)
      oecd_preview_data(preview)
      incProgress(0.3, detail = "done")
    })
    
    showNotification("OECD data loaded (Database)", type = "message", duration = 3)
  })
  
  # download: word (auto tab)
  
  output$download_word <- downloadHandler(
    filename = function() {
      mm <- reference_manual_month()
      label <- if (!is.null(mm) && nzchar(mm)) manual_month_to_display(mm) else format(Sys.Date(), "%B %Y")
      paste0("Labour Market Stats Briefing - ", label, ".docx")
    },
    content = function(file) {
      
      tryCatch({
        withProgress(message = "generating word document...", value = 0, {
          
          incProgress(0.2, detail = "loading...")
          
          if (!requireNamespace("officer", quietly = TRUE)) {
            stop("officer package not installed")
          }
          
          if (!file.exists(template_path)) {
            stop("Template file (ManualDB.docx) not found")
          }
          
          incProgress(0.4, detail = "generating...")
          
          source(word_script_path, local = FALSE)
          
          mm <- reference_manual_month()
          vac_mode <- auto_selected_vac_period()
          pay_mode <- auto_selected_pay_period()
          month_override <- mm
          
          generate_word_output(
            template_path = template_path,
            output_path = file,
            calculations_path = calculations_path,
            config_path = config_path,
            summary_path = summary_path,
            top_ten_path = top_ten_path,
            manual_month_override = month_override,
            vacancies_mode_override = vac_mode,
            payroll_mode_override = pay_mode,
            contact_names = input$auto_contact_names
          )
          
          incProgress(0.4, detail = "done")
        })
        
        showNotification("Word document generated!", type = "message", duration = 3)
        
      }, error = function(e) {
        message("Word download error: ", e$message)
        showNotification(paste("Word error:", e$message), type = "error", duration = 5)
        
        # write a fallback docx so the download doesn't silently fail
        if (requireNamespace("officer", quietly = TRUE)) {
          doc <- officer::read_docx()
          doc <- officer::body_add_par(doc, "Error Generating Brief", style = "heading 1")
          doc <- officer::body_add_par(doc, paste("Error:", e$message))
          doc <- officer::body_add_par(doc, "Please check the R console for details.")
          print(doc, target = file)
        } else {
          writeLines(paste("Error:", e$message), con = file)
        }
      })
    }
  )
  
  
  output$download_excel <- downloadHandler(
    filename = function() {
      mm <- reference_manual_month()
      label <- if (!is.null(mm) && nzchar(mm)) manual_month_to_display(mm) else format(Sys.Date(), "%B %Y")
      paste0("LM Stats Audit - ", label, ".xlsx")
    },
    content = function(file) {
      tryCatch({
        withProgress(message = "generating excel workbook...", value = 0, {
          
          incProgress(0.2, detail = "loading...")
          if (!requireNamespace("openxlsx", quietly = TRUE)) {
            stop("openxlsx package not installed")
          }
          
          excel_env <- new.env(parent = globalenv())
          source(excel_script_path, local = excel_env)
          
          if (!exists("create_audit_workbook", envir = excel_env)) {
            stop("create_audit_workbook() not found after sourcing excel_audit_workbook.R")
          }
          
          incProgress(0.5, detail = "generating...")
          mm <- reference_manual_month()
          vac_mode <- auto_selected_vac_period()
          pay_mode <- auto_selected_pay_period()
          month_override <- mm
          tmp_xlsx <- tempfile(fileext = ".xlsx")
          excel_env$create_audit_workbook(
            output_path = tmp_xlsx,
            file_a01 = uploaded_files$a01,
            file_hr1 = uploaded_files$hr1,
            file_x09 = uploaded_files$x09,
            file_rtisa = uploaded_files$rtisa,
            file_cla01 = uploaded_files$cla01,
            file_x02 = uploaded_files$x02,
            file_oecd_unemp = .oecd_source("unemp"),
            file_oecd_emp = .oecd_source("emp"),
            file_oecd_inact = .oecd_source("inact"),
            calculations_path = calculations_path,
            config_path = config_path,
            vacancies_mode = vac_mode,
            payroll_mode = pay_mode,
            manual_month_override = month_override,
            verbose = FALSE
          )
          
          incProgress(0.3, detail = "done")
          ok <- file.copy(tmp_xlsx, file, overwrite = TRUE)
          if (!isTRUE(ok) || !file.exists(file)) {
            stop("Excel workbook could not be copied to Shiny download location")
          }
        })
        
        showNotification("Excel workbook generated", type = "message", duration = 3)
        
      }, error = function(e) {
        # return a valid xlsx with error info so browser doesn't hang
        message("Excel download error: ", e$message)
        showNotification(paste("Excel error:", e$message), type = "error", duration = 5)
        
        if (requireNamespace("openxlsx", quietly = TRUE)) {
          tmp_xlsx <- tempfile(fileext = ".xlsx")
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "Error")
          openxlsx::writeData(wb, "Error", data.frame(
            Error = paste("Failed to generate workbook:", e$message),
            Suggestion = "Check database connectivity / package availability, then try again."
          ))
          openxlsx::saveWorkbook(wb, tmp_xlsx, overwrite = TRUE)
          file.copy(tmp_xlsx, file, overwrite = TRUE)
        } else {
          writeLines(paste("Failed to generate Excel workbook:", e$message), con = file)
        }
      })
    }
  )
  
  
  # manual tab
  
  .check_manual_ready <- function() {
    if (is.null(uploaded_files$a01)) {
      showNotification("Upload at least the A01 file", type = "warning", duration = 5)
      return(FALSE)
    }
    missing <- c()
    if (is.null(uploaded_files$hr1))   missing <- c(missing, "HR1 (redundancy notifications)")
    if (is.null(uploaded_files$x09))   missing <- c(missing, "X09 (real wages/CPI)")
    if (is.null(uploaded_files$rtisa)) missing <- c(missing, "RTISA (payroll/sector)")
    if (length(missing) > 0) {
      showNotification(
        paste0("Proceeding without: ", paste(missing, collapse = ", "),
               ". Those sections will show \u2014."),
        type = "message", duration = 8
      )
    }
    TRUE
  }
  
  # manual preview: dashboard (excel upload)
  observeEvent(input$manual_preview_dashboard, {
    if (!.check_manual_ready()) return()
    
    withProgress(message = "loading dashboard...", value = 0, {
      
      incProgress(0.2, detail = "calculating...")
      
      calc_env <- new.env(parent = globalenv())
      
      source(excel_calc_path, local = calc_env)
      source("utils/helpers.R", local = calc_env)
      detected_mm <- calc_env$run_calculations_from_excel(
        manual_month = NULL,
        file_a01 = uploaded_files$a01, file_hr1 = uploaded_files$hr1,
        file_x09 = uploaded_files$x09, file_rtisa = uploaded_files$rtisa,
        vac_end_override = .parse_period_end(.selected_vac_label()),
        payroll_end_override = .parse_period_end(.selected_pay_label()),
        target_env = calc_env
      )
      .update_ref_month(detected_mm)
      
      incProgress(0.6, detail = "generating...")
      
      gv <- function(name) {
        if (exists(name, envir = calc_env)) {
          val <- get(name, envir = calc_env)
          if (is.numeric(val)) return(val)
        }
        NA_real_
      }
      
      metrics <- list(
        list(name = "Employment 16+ (000s)", cur = gv("emp16_cur") / 1000, dq = gv("emp16_dq") / 1000, dy = gv("emp16_dy") / 1000, dc = gv("emp16_dc") / 1000, de = gv("emp16_de") / 1000, invert = FALSE, type = "count"),
        list(name = "Employment rate 16-64 (%)", cur = gv("emp_rt_cur"), dq = gv("emp_rt_dq"), dy = gv("emp_rt_dy"), dc = gv("emp_rt_dc"), de = gv("emp_rt_de"), invert = FALSE, type = "rate"),
        list(name = "Unemployment 16+ (000s)", cur = gv("unemp16_cur") / 1000, dq = gv("unemp16_dq") / 1000, dy = gv("unemp16_dy") / 1000, dc = gv("unemp16_dc") / 1000, de = gv("unemp16_de") / 1000, invert = TRUE, type = "count"),
        list(name = "Unemployment rate 16+ (%)", cur = gv("unemp_rt_cur"), dq = gv("unemp_rt_dq"), dy = gv("unemp_rt_dy"), dc = gv("unemp_rt_dc"), de = gv("unemp_rt_de"), invert = TRUE, type = "rate"),
        list(name = "Inactivity 16-64 (000s)", cur = gv("inact_cur") / 1000, dq = gv("inact_dq") / 1000, dy = gv("inact_dy") / 1000, dc = gv("inact_dc") / 1000, de = gv("inact_de") / 1000, invert = TRUE, type = "count"),
        list(name = "Inactivity 50-64 (000s)", cur = gv("inact5064_cur") / 1000, dq = gv("inact5064_dq") / 1000, dy = gv("inact5064_dy") / 1000, dc = gv("inact5064_dc") / 1000, de = gv("inact5064_de") / 1000, invert = TRUE, type = "count"),
        list(name = "Inactivity rate 16-64 (%)", cur = gv("inact_rt_cur"), dq = gv("inact_rt_dq"), dy = gv("inact_rt_dy"), dc = gv("inact_rt_dc"), de = gv("inact_rt_de"), invert = TRUE, type = "rate"),
        list(name = "Inactivity rate 50-64 (%)", cur = gv("inact5064_rt_cur"), dq = gv("inact5064_rt_dq"), dy = gv("inact5064_rt_dy"), dc = gv("inact5064_rt_dc"), de = gv("inact5064_rt_de"), invert = TRUE, type = "rate"),
        list(name = "Vacancies (000s)", cur = gv("vac_cur"), dq = gv("vac_dq"), dy = gv("vac_dy"), dc = gv("vac_dc"), de = gv("vac_de"), invert = NA, type = "exempt"),
        list(name = "Payroll employees (000s)", cur = gv("payroll_cur"), dq = gv("payroll_dq"), dy = gv("payroll_dy"), dc = gv("payroll_dc"), de = gv("payroll_de"), invert = FALSE, type = "exempt"),
        list(name = "Wages total pay (%)", cur = gv("latest_wages"), dq = gv("wages_change_q"), dy = gv("wages_change_y"), dc = gv("wages_change_covid"), de = gv("wages_change_election"), invert = FALSE, type = "wages"),
        list(name = "Wages CPI-adjusted (%)", cur = gv("latest_wages_cpi"), dq = gv("wages_cpi_change_q"), dy = gv("wages_cpi_change_y"), dc = gv("wages_cpi_change_covid"), de = gv("wages_cpi_change_election"), invert = FALSE, type = "wages")
      )
      
      incProgress(0.2, detail = "done")
      dashboard_data(metrics)
    })
    
    showNotification("Dashboard loaded (Manual Upload)", type = "message", duration = 3)
  })
  
  # manual preview: top ten
  observeEvent(input$manual_preview_topten, {
    if (!.check_manual_ready()) return()
    
    withProgress(message = "loading top ten...", value = 0, {
      
      incProgress(0.2, detail = "calculating...")
      
      if (file.exists(config_path)) source(config_path, local = FALSE)
      source("utils/helpers.R", local = FALSE)
      
      source(excel_calc_path, local = FALSE)
      detected_mm <- run_calculations_from_excel(
        manual_month = NULL,
        file_a01 = uploaded_files$a01, file_hr1 = uploaded_files$hr1,
        file_x09 = uploaded_files$x09, file_rtisa = uploaded_files$rtisa,
        target_env = globalenv()
      )
      manual_month <<- detected_mm
      .update_ref_month(detected_mm)
      
      incProgress(0.5, detail = "generating...")
      
      source(top_ten_path, local = FALSE)
      
      if (exists("generate_top_ten")) {
        top10 <- tryCatch(generate_top_ten(), error = function(e) {
          showNotification(paste("Top ten error:", e$message), type = "error")
          NULL
        })
        if (!is.null(top10)) topten_data(top10)
      }
      
      incProgress(0.3, detail = "done")
    })
    
    showNotification("Top Ten loaded (Manual Upload)", type = "message", duration = 3)
  })
  
  # manual preview: summary
  summary_data <- reactiveVal(NULL)
  
  observeEvent(input$manual_preview_summary, {
    if (!.check_manual_ready()) return()
    
    withProgress(message = "generating summary...", value = 0, {
      incProgress(0.2, detail = "calculating...")
      
      source("utils/helpers.R", local = FALSE)
      source(excel_calc_path, local = FALSE)
      if (file.exists(config_path)) source(config_path, local = FALSE)
      
      detected_mm <- run_calculations_from_excel(
        manual_month = NULL,
        file_a01 = uploaded_files$a01, file_hr1 = uploaded_files$hr1,
        file_x09 = uploaded_files$x09, file_rtisa = uploaded_files$rtisa,
        target_env = globalenv()
      )
      manual_month <<- detected_mm
      .update_ref_month(detected_mm)
      
      incProgress(0.5, detail = "generating...")
      source(summary_path, local = FALSE)
      
      result <- tryCatch(generate_summary(), error = function(e) {
        showNotification(paste("Summary error:", e$message), type = "error")
        NULL
      })
      if (!is.null(result)) summary_data(result)
      incProgress(0.3, detail = "done")
    })
    
    showNotification("Summary generated (Manual Upload)", type = "message", duration = 3)
  })
  
  # manual preview: oecd
  oecd_preview_data <- reactiveVal(NULL)
  
  # shared builder for oecd preview — used by both manual and auto tabs
  .build_oecd_preview <- function(unemp_data, emp_data, inact_data) {
    country_order <- c("United Kingdom", "United States", "France", "Germany",
                       "Italy", "Spain", "Canada", "Japan", "Euro area")
    g7_members <- c("United Kingdom", "United States", "France", "Germany",
                    "Italy", "Canada", "Japan")
    
    # override uk row with ons-derived rates when available
    .override_uk <- function(data, ons_val, tp) {
      if (is.na(ons_val)) return(data)
      uk_row <- data.frame(country = "United Kingdom", period = tp, value = ons_val,
                           stringsAsFactors = FALSE)
      if (is.null(data)) return(uk_row)
      data <- data[data$country != "United Kingdom", , drop = FALSE]
      rbind(data, uk_row)
    }
    .gv <- function(name) if (exists(name, envir = globalenv())) get(name, envir = globalenv()) else NA_real_
    uk_ur <- .gv("unemp_rt_cur"); uk_er <- .gv("emp_rt_cur"); uk_ir <- .gv("inact_rt_cur")
    mm <- if (exists("manual_month", envir = globalenv())) get("manual_month", envir = globalenv()) else ""
    uk_tp <- {
      mm2 <- tolower(gsub("[[:space:]]+", "", as.character(mm)))
      mon3 <- substr(gsub("[^a-z]", "", mm2), 1, 3)
      yr <- as.integer(substr(gsub("[^0-9]", "", mm2), 1, 4))
      m <- match(mon3, tolower(month.abb))
      if (!is.na(m) && !is.na(yr)) paste0(yr, "-Q", ceiling(m / 3)) else NA_character_
    }
    if (!is.na(uk_ur) || !is.na(uk_er) || !is.na(uk_ir)) {
      unemp_data <- .override_uk(unemp_data, uk_ur, uk_tp)
      emp_data   <- .override_uk(emp_data,   uk_er, uk_tp)
      inact_data <- .override_uk(inact_data, uk_ir, uk_tp)
    }
    
    .get_val <- function(data, country) {
      if (is.null(data)) return(list(period = NA_character_, value = NA_real_))
      idx <- match(country, data$country)
      if (is.na(idx)) return(list(period = NA_character_, value = NA_real_))
      list(period = data$period[idx], value = data$value[idx])
    }
    
    .fmt <- function(v) {
      if (is.na(v)) "\u2014" else paste0(formatC(round(v, 1), format = "f", digits = 1), "%")
    }
    
    display_names <- c(
      "United Kingdom" = "UK", "United States" = "United States",
      "France" = "France", "Germany" = "Germany", "Italy" = "Italy",
      "Spain" = "Spain", "Canada" = "Canada", "Japan" = "Japan",
      "Euro area" = "Euro Area"
    )
    
    # find the most common latest period across all data to detect outliers
    all_periods <- c(
      if (!is.null(unemp_data)) unemp_data$period else character(0),
      if (!is.null(emp_data))   emp_data$period   else character(0),
      if (!is.null(inact_data)) inact_data$period  else character(0)
    )
    all_periods <- all_periods[!is.na(all_periods)]
    
    footnotes <- character(0)
    
    rows <- lapply(country_order, function(country) {
      u  <- .get_val(unemp_data, country)
      e  <- .get_val(emp_data,   country)
      ia <- .get_val(inact_data, country)
      
      # row period = earliest of available metric periods (most conservative)
      avail <- c(u$period, e$period, ia$period)
      avail <- avail[!is.na(avail)]
      tp <- if (length(avail) > 0) sort(avail, decreasing = TRUE)[1] else NA_character_
      
      # detect cells from older periods and mark with **
      u_str  <- .fmt(u$value)
      e_str  <- .fmt(e$value)
      ia_str <- .fmt(ia$value)
      
      dname <- display_names[[country]]
      
      if (!is.na(tp)) {
        stale <- character(0)
        if (!is.na(u$period) && u$period != tp) {
          u_str <- paste0(u_str, "**")
          stale <- c(stale, paste0(dname, " unemployment rate from ", u$period))
        }
        if (!is.na(e$period) && e$period != tp) {
          e_str <- paste0(e_str, "**")
          stale <- c(stale, paste0(dname, " employment rate from ", e$period))
        }
        if (!is.na(ia$period) && ia$period != tp) {
          ia_str <- paste0(ia_str, "**")
          stale <- c(stale, paste0(dname, " inactivity rate from ", ia$period))
        }
        if (length(stale) > 0) footnotes <<- c(footnotes, stale)
      }
      
      if (country == "United Kingdom" && !is.na(tp)) tp <- paste0(tp, "*")
      list(
        country = dname,
        period  = if (is.na(tp)) "\u2014" else tp,
        unemp   = u_str,
        emp     = e_str,
        inact   = ia_str
      )
    })
    
    # g7 average row
    .g7_avg <- function(data) {
      if (is.null(data)) return(NA_real_)
      vals <- data$value[data$country %in% g7_members]
      vals <- vals[!is.na(vals)]
      if (length(vals) == 0) return(NA_real_)
      mean(vals)
    }
    g7_ur <- .g7_avg(unemp_data); g7_er <- .g7_avg(emp_data); g7_ir <- .g7_avg(inact_data)
    g7_periods <- character(0)
    for (d in list(unemp_data, emp_data, inact_data)) {
      if (!is.null(d)) {
        p <- d$period[d$country %in% g7_members]
        g7_periods <- c(g7_periods, p[!is.na(p)])
      }
    }
    g7_tp <- if (length(g7_periods) > 0) sort(unique(g7_periods), decreasing = TRUE)[1] else "\u2014"
    
    g7_row <- list(
      country = "G7 Average", period = g7_tp,
      unemp = .fmt(g7_ur), emp = .fmt(g7_er), inact = .fmt(g7_ir)
    )
    rows <- append(rows, list(g7_row), after = 8)
    
    # generate bullet points
    source("utils/word_helpers.R", local = TRUE)
    bullets <- .generate_oecd_bullets(unemp_data, emp_data, inact_data)
    
    # build ** footnote text
    stale_note <- if (length(footnotes) > 0) {
      paste0("**Latest ", paste(footnotes, collapse = ". "), ".")
    } else NULL
    
    list(rows = rows, bullets = bullets, stale_note = stale_note)
  }
  
  observeEvent(input$manual_preview_oecd, {
    unemp_src <- .oecd_source("unemp")
    emp_src   <- .oecd_source("emp")
    inact_src <- .oecd_source("inact")
    has_any <- !is.null(unemp_src) || !is.null(emp_src) || !is.null(inact_src)
    if (!has_any) {
      showNotification("OECD data not available. Auto-fetch failed \u2014 upload the 3 OECD CSVs manually to override.", type = "warning")
      return()
    }
    
    # src may be a file path (uploaded) or a pre-fetched data.frame (auto db)
    .coerce_oecd <- function(x) {
      if (is.null(x)) return(NULL)
      if (is.data.frame(x)) return(x)
      tryCatch(.read_oecd_latest(x), error = function(e) NULL)
    }
    
    withProgress(message = "loading oecd data...", value = 0, {
      source("utils/manual_word_output.R", local = TRUE)
      incProgress(0.3, detail = "loading...")
      unemp_data <- .coerce_oecd(unemp_src)
      emp_data   <- .coerce_oecd(emp_src)
      incProgress(0.5, detail = "generating...")
      inact_data <- .coerce_oecd(inact_src)
      
      preview <- .build_oecd_preview(unemp_data, emp_data, inact_data)
      oecd_preview_data(preview)
      incProgress(0.2, detail = "done")
    })
    
    showNotification("OECD data loaded", type = "message", duration = 3)
  })
  
  # manual download: word
  output$manual_download_word <- downloadHandler(
    filename = function() {
      mm <- reference_manual_month()
      label <- if (!is.null(mm) && nzchar(mm)) manual_month_to_display(mm) else format(Sys.Date(), "%B %Y")
      paste0("Labour Market Stats Briefing - ", label, ".docx")
    },
    content = function(file) {
      if (is.null(uploaded_files$a01)) {
        showNotification("Upload at least the A01 file first", type = "warning")
        doc <- officer::read_docx()
        doc <- officer::body_add_par(doc, "Upload the A01 file to generate.", style = "heading 1")
        print(doc, target = file)
        return()
      }
      
      tryCatch({
        withProgress(message = "generating word document...", value = 0, {
          
          incProgress(0.2, detail = "loading...")
          
          source("utils/helpers.R", local = FALSE)
          source(excel_calc_path, local = FALSE)
          if (file.exists(config_path)) source(config_path, local = FALSE)
          
          incProgress(0.3, detail = "calculating...")
          
          detected_mm <- run_calculations_from_excel(
            manual_month = NULL,
            file_a01 = uploaded_files$a01, file_hr1 = uploaded_files$hr1,
            file_x09 = uploaded_files$x09, file_rtisa = uploaded_files$rtisa,
            payroll_end_override = .parse_period_end(.selected_pay_label()),
            target_env = globalenv()
          )
          manual_month <<- detected_mm
          .update_ref_month(detected_mm)
          
          incProgress(0.2, detail = "generating...")
          
          source(summary_path, local = FALSE)
          source(top_ten_path, local = FALSE)
          
          fallback_lines <- function() {
            stats <- list()
            for (i in 1:10) stats[[paste0("line", i)]] <- "(Data unavailable)"
            stats
          }
          summary_lines <- tryCatch(generate_summary(), error = function(e) fallback_lines())
          top10_lines <- tryCatch(generate_top_ten(), error = function(e) fallback_lines())
          
          # use ManualDB.docx template
          manual_template <- "utils/ManualDB.docx"
          if (file.exists(manual_template)) {
            source("utils/manual_word_output.R", local = FALSE)
            generate_manual_word_output(
              manual_month = manual_month,
              file_a01 = uploaded_files$a01, file_hr1 = uploaded_files$hr1,
              file_x09 = uploaded_files$x09, file_rtisa = uploaded_files$rtisa,
              file_oecd_unemp = .oecd_source("unemp"),
              file_oecd_emp   = .oecd_source("emp"),
              file_oecd_inact = .oecd_source("inact"),
              vac_end_override = .parse_period_end(.selected_vac_label()),
              payroll_end_override = .parse_period_end(.selected_pay_label()),
              summary_override = summary_lines,
              top_ten_override = top10_lines,
              template_path = manual_template,
              output_path = file,
              contact_names = input$contact_names,
              verbose = FALSE
            )
          } else {
            stop("No Word template found (ManualDB.docx)")
          }
          
          incProgress(0.1, detail = "done")
        })
        
        showNotification("Word document generated (Manual Upload)", type = "message", duration = 3)
        
      }, error = function(e) {
        message("Manual Word error: ", e$message)
        showNotification(
          paste("Word generation failed:", e$message),
          type = "error", duration = 10
        )
        # write something so the download doesn't silently fail
        writeLines(paste("Generation failed:", e$message), con = file)
      })
    }
  )
  
  # manual download: excel
  output$manual_download_excel <- downloadHandler(
    filename = function() {
      mm <- reference_manual_month()
      label <- if (!is.null(mm) && nzchar(mm)) manual_month_to_display(mm) else format(Sys.Date(), "%B %Y")
      paste0("LM Stats Audit - ", label, ".xlsx")
    },
    content = function(file) {
      if (is.null(uploaded_files$a01)) {
        showNotification("Upload at least the A01 file first", type = "warning")
        if (requireNamespace("openxlsx", quietly = TRUE)) {
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "Error")
          openxlsx::writeData(wb, "Error", data.frame(Error = "Upload the A01 file to generate."))
          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
        }
        return()
      }
      
      tryCatch({
        withProgress(message = "generating excel workbook...", value = 0, {
          incProgress(0.2, detail = "loading...")
          source("utils/helpers.R", local = FALSE)
          source(excel_calc_path, local = FALSE)
          if (file.exists(config_path)) source(config_path, local = FALSE)
          
          incProgress(0.4, detail = "calculating...")
          detected_mm <- run_calculations_from_excel(
            manual_month = NULL,
            file_a01 = uploaded_files$a01, file_hr1 = uploaded_files$hr1,
            file_x09 = uploaded_files$x09, file_rtisa = uploaded_files$rtisa,
            vac_end_override = .parse_period_end(.selected_vac_label()),
            payroll_end_override = .parse_period_end(.selected_pay_label()),
            target_env = globalenv()
          )
          manual_month <<- detected_mm
          .update_ref_month(detected_mm)
          
          incProgress(0.3, detail = "generating...")
          excel_env <- new.env(parent = globalenv())
          source(excel_script_path, local = excel_env)
          tmp_xlsx <- tempfile(fileext = ".xlsx")
          excel_env$create_audit_workbook(
            output_path = tmp_xlsx,
            file_a01 = uploaded_files$a01,
            file_hr1 = uploaded_files$hr1,
            file_x09 = uploaded_files$x09,
            file_rtisa = uploaded_files$rtisa,
            file_cla01 = uploaded_files$cla01,
            file_x02 = uploaded_files$x02,
            file_oecd_unemp = .oecd_source("unemp"),
            file_oecd_emp = .oecd_source("emp"),
            file_oecd_inact = .oecd_source("inact"),
            calculations_path = calculations_path,
            config_path = config_path,
            vacancies_mode = selected_vac_period(),
            payroll_mode = selected_pay_period(),
            verbose = FALSE
          )
          
          incProgress(0.1, detail = "done")
          file.copy(tmp_xlsx, file, overwrite = TRUE)
        })
        showNotification("Excel workbook generated (manual mode)", type = "message", duration = 3)
      }, error = function(e) {
        message("Manual Excel error: ", e$message)
        showNotification(paste("Excel error:", e$message), type = "error", duration = 5)
        if (requireNamespace("openxlsx", quietly = TRUE)) {
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "Error")
          openxlsx::writeData(wb, "Error", data.frame(Error = paste("Failed:", e$message)))
          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
        }
      })
    }
  )
  
  # render: dashboard preview
  output$dashboard_preview <- renderUI({
    metrics <- dashboard_data()
    
    if (is.null(metrics)) {
      return(div(
        p(class = "govuk-body", "Click 'Preview Dashboard' to load statistics."),
        tags$ul(class = "govuk-list",
                tags$li("Employment and unemployment figures"),
                tags$li("Inactivity rates"),
                tags$li("Vacancies and payroll data"),
                tags$li("Wage statistics")
        )
      ))
    }
    
    format_change <- function(val, invert, type) {
      val <- suppressWarnings(as.numeric(gsub("^\\+", "", as.character(val))))
      if (is.na(val)) return(tags$span(class = "stat-neutral", "-"))
      
      css_class <- if (is.na(invert)) "stat-neutral"
      else if (val > 0) { if (invert) "stat-negative" else "stat-positive" }
      else if (val < 0) { if (invert) "stat-positive" else "stat-negative" }
      else "stat-neutral"
      
      sign_str <- if (val > 0) "+" else if (val < 0) "-" else ""
      abs_val <- abs(val)
      
      formatted <- if (type == "rate") paste0(sign_str, round(abs_val, 1), "pp")
      else if (type == "wages") paste0(sign_str, "£", format(round(abs_val), big.mark = ","))
      else paste0(sign_str, format(round(abs_val), big.mark = ","))
      
      tags$span(class = css_class, formatted)
    }
    
    format_current <- function(val, type) {
      val <- suppressWarnings(as.numeric(gsub("^\\+", "", as.character(val))))
      if (is.na(val)) return("-")
      if (type == "rate" || type == "wages") paste0(round(val, 1), "%")
      else format(round(val), big.mark = ",")
    }
    
    rows <- lapply(metrics, function(m) {
      tags$tr(
        tags$td(m$name),
        tags$td(format_current(m$cur, m$type)),
        tags$td(format_change(m$dq, m$invert, m$type)),
        tags$td(format_change(m$dy, m$invert, m$type)),
        tags$td(format_change(m$dc, m$invert, m$type)),
        tags$td(format_change(m$de, m$invert, m$type))
      )
    })
    
    tags$table(class = "stats-table",
               tags$thead(tags$tr(
                 tags$th("Metric"), tags$th("Current"), tags$th("vs Qtr"),
                 tags$th("vs Year"), tags$th("vs Covid"), tags$th("vs Election")
               )),
               tags$tbody(rows)
    )
  })
  
  # render: top ten preview
  output$topten_preview <- renderUI({
    top10 <- topten_data()
    
    if (is.null(top10)) {
      return(div(
        p(class = "govuk-body", "Click 'Preview Top Ten Stats' to load statistics."),
        tags$ul(class = "govuk-list",
                tags$li("Wage growth (nominal and CPI-adjusted)"),
                tags$li("Employment and unemployment rates"),
                tags$li("Payroll employment"),
                tags$li("Inactivity trends"),
                tags$li("Vacancies and redundancies")
        )
      ))
    }
    
    items <- lapply(1:10, function(i) {
      line_key <- paste0("line", i)
      line_text <- top10[[line_key]]
      if (is.null(line_text) || line_text == "") line_text <- "(Data not available)"
      tags$li(line_text)
    })
    
    tags$ol(class = "top-ten-list", items)
  })
  
  # render: summary preview
  output$summary_preview <- renderUI({
    summ <- summary_data()
    if (is.null(summ)) {
      return(p(class = "govuk-body", "Click 'Summary' to generate the narrative."))
    }
    show_lines <- setdiff(1:10, c(3, 6, 7))
    items <- lapply(show_lines, function(i) {
      txt <- summ[[paste0("line", i)]]
      if (is.null(txt) || txt == "") txt <- "(Data not available)"
      tags$li(txt)
    })
    tags$ol(class = "top-ten-list", items)
  })
  
  # render: oecd preview
  output$oecd_preview <- renderUI({
    pd <- oecd_preview_data()
    if (is.null(pd)) {
      return(p(class = "govuk-body", "Click 'OECD' to preview uploaded international data."))
    }
    rows       <- pd$rows
    bullets    <- pd$bullets
    stale_note <- pd$stale_note
    
    # match word briefing table styling
    header_style <- paste0(
      "background-color:#1f3864; color:#ffffff; font-weight:bold;",
      "padding:8px 10px; text-align:center; border:1px solid #ffffff;"
    )
    country_cell_style <- paste0(
      "background-color:#1f3864; color:#ffffff; font-weight:bold;",
      "padding:8px 10px; text-align:center; border:1px solid #ffffff;"
    )
    data_cell_style <- paste0(
      "padding:8px 10px; text-align:center;",
      "border:1px solid #b0b0b0; background-color:#ffffff;"
    )
    alt_cell_style <- paste0(
      "padding:8px 10px; text-align:center;",
      "border:1px solid #b0b0b0; background-color:#dce6f1;"
    )
    
    header_row <- tags$tr(
      tags$th(style = header_style, ""),
      tags$th(style = header_style, "Time period¹"),
      tags$th(style = header_style, "Unemployment rate (15+², %)"),
      tags$th(style = header_style, "Employment rate (15-64², %)"),
      tags$th(style = header_style, "Inactivity Rate (15-64², %)")
    )
    
    data_rows <- lapply(seq_along(rows), function(i) {
      r   <- rows[[i]]
      sty <- if (i %% 2 == 0) alt_cell_style else data_cell_style
      tags$tr(
        tags$td(style = country_cell_style, r$country),
        tags$td(style = sty, r$period),
        tags$td(style = sty, r$unemp),
        tags$td(style = sty, r$emp),
        tags$td(style = sty, r$inact)
      )
    })
    
    footnote_parts <- list(
      tags$em(paste0(
        "Source: OECD Infra-annual labour statistics. *Latest UK data from ONS Labour Force Survey. ",
        "\u00b9Note: Included is the latest OECD data. Countries release labour market statistics on different schedules ",
        "and so reference periods vary, with some outdated. Comparisons should be treated with caution. ",
        "\u00b2Age groups differ from OECD standard where UK data is used."
      ))
    )
    if (!is.null(stale_note)) {
      footnote_parts <- c(footnote_parts, list(tags$br(), tags$em(stale_note)))
    }
    footnote <- tags$p(
      style = "font-size:12px; color:#505050; margin-top:10px;",
      footnote_parts
    )
    
    # bullet points below footnote
    bullet_html <- NULL
    if (!is.null(bullets)) {
      blist <- Filter(nzchar, c(bullets$bullet1, bullets$bullet2, bullets$bullet3))
      if (length(blist) > 0) {
        bullet_html <- tags$ul(
          style = "margin-top:12px; font-size:13px; line-height:1.6;",
          lapply(blist, function(b) tags$li(style = "margin-bottom:6px;", tags$strong(b)))
        )
      }
    }
    
    tagList(
      div(style = "overflow-x:auto; margin-bottom:8px;",
          tags$table(
            style = "border-collapse:collapse; width:100%; font-size:14px; font-family:Arial,sans-serif;",
            tags$thead(header_row),
            tags$tbody(data_rows)
          )
      ),
      footnote,
      bullet_html
    )
  })
}

shinyApp(ui = ui, server = server)