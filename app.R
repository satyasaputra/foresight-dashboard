library(shiny)
library(shinydashboard)
library(forecast)
library(ggplot2)
library(tseries)
library(DT)
library(readxl)
library(shinycssloaders)
library(shinyBS)
library(plotly)

# ==============================================================================
# HELPER: DATASET CONTOH & TEMA GRAFIK
# ==============================================================================
get_sample_dataset <- function() {
  sample_path <- file.path("data", "sample_data.csv")
  if (file.exists(sample_path)) {
    df <- read.csv(sample_path, stringsAsFactors = FALSE)
    df$Tahun <- as.character(df$Tahun)
    return(df)
  }
  # Fallback jika dijalankan dari direktori berbeda
  data.frame(
    Tahun = as.character(rep(2022:2025, each = 12)),
    Bulan = rep(c("Januari", "Februari", "Maret", "April", "Mei", "Juni",
                  "Juli", "Agustus", "September", "Oktober", "November", "Desember"), 4),
    Penjualan_Produk = c(
      1240, 1180, 1310, 1390, 1480, 1620, 1590, 1450, 1410, 1520, 1680, 1920,
      1410, 1350, 1490, 1580, 1690, 1850, 1810, 1660, 1610, 1740, 1910, 2190,
      1610, 1540, 1700, 1810, 1930, 2110, 2060, 1890, 1840, 1990, 2180, 2490,
      1830, 1760, 1940, 2060, 2200, 2410, 2350, 2160, 2100, 2270, 2490, 2840
    ),
    Pengunjung_Website = c(
      15200, 14600, 16100, 16900, 18200, 19800, 19400, 17800, 17300, 18600, 20400, 23100,
      17100, 16500, 18200, 19100, 20600, 22400, 21900, 20100, 19600, 21100, 23200, 26400,
      19500, 18800, 20700, 21800, 23400, 25600, 24900, 22900, 22300, 24100, 26400, 30100,
      22200, 21400, 23600, 24900, 26700, 29200, 28500, 26200, 25500, 27500, 30200, 34400
    ),
    stringsAsFactors = FALSE
  )
}

fmt_num_axis <- function(x) {
  vapply(x, function(val) {
    if (is.na(val)) return("")
    av <- abs(val)
    if (av >= 1e9) {
      paste0(format(round(val / 1e9, 2), trim = TRUE, drop0trailing = TRUE), " Miliar")
    } else if (av >= 1e6) {
      paste0(format(round(val / 1e6, 2), trim = TRUE, drop0trailing = TRUE), " Jt")
    } else if (av >= 1000) {
      digits <- if (abs(val - round(val)) < 1e-6) 0 else 1
      format(round(val, digits), big.mark = ",", decimal.mark = ".", scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
    } else {
      format(round(val, 2), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
    }
  }, character(1))
}

bridge_series_df <- function(base_ts, target_ts, series_label) {
  t_base <- as.numeric(time(base_ts))
  y_base <- as.numeric(base_ts)
  valid_base <- which(!is.na(y_base))
  t_target <- as.numeric(time(target_ts))
  y_target <- as.numeric(target_ts)
  if (length(valid_base) == 0 || length(y_target) == 0) {
    return(data.frame(time = numeric(0), value = numeric(0), series = character(0), stringsAsFactors = FALSE))
  }
  last_idx <- tail(valid_base, 1)
  data.frame(
    time = c(t_base[last_idx], t_target),
    value = c(y_base[last_idx], y_target),
    series = series_label,
    stringsAsFactors = FALSE
  )
}

theme_foresight <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      panel.background = element_rect(fill = "#FFFDF7", color = NA),
      plot.background = element_rect(fill = "#FFFFFF", color = NA),
      panel.border = element_rect(fill = NA, color = "#CBD5E1", linewidth = 0.8),
      panel.grid.major = element_line(color = "#E2E8F0", linewidth = 0.45, linetype = "dashed"),
      panel.grid.minor = element_blank(),
      strip.background = element_rect(fill = "#E0F2FE", color = "#94A3B8", linewidth = 0.7),
      strip.text = element_text(color = "#0F172A", face = "bold", size = 10.5, margin = margin(t = 5, b = 5)),
      text = element_text(color = "#1E293B"),
      plot.title = element_text(color = "#0F172A", face = "bold", size = 13.5, hjust = 0.5, margin = margin(b = 6)),
      plot.subtitle = element_text(color = "#475569", size = 10, hjust = 0.5, margin = margin(b = 10)),
      axis.title = element_text(color = "#1E293B", face = "bold", size = 10.5),
      axis.text = element_text(color = "#475569", size = 9.5),
      legend.position = "bottom",
      legend.background = element_rect(fill = "#FFFDF7", color = "#E2E8F0", linewidth = 0.5),
      legend.key = element_rect(fill = "transparent", color = NA),
      legend.title = element_text(color = "#0F172A", face = "bold", size = 10),
      legend.text = element_text(color = "#334155", size = 9.5),
      plot.margin = margin(t = 12, r = 16, b = 10, l = 12)
    )
}

apply_plotly_theme <- function(p_gg, unified_hover = TRUE, show_legend = TRUE, auto_margin_y = FALSE) {
  title_txt <- if (!is.null(p_gg$labels$title) && nzchar(p_gg$labels$title)) p_gg$labels$title else ""
  p <- ggplotly(p_gg) %>%
    layout(
      autosize = TRUE,
      paper_bgcolor = "#FFFFFF",
      plot_bgcolor = "#FFFDF7",
      font = list(family = "Nunito, sans-serif", color = "#1E293B", size = 12),
      margin = list(t = 56, r = 28, b = if (show_legend) 104 else 52, l = if (auto_margin_y) 24 else 72),
      title = list(
        text = if (nzchar(title_txt)) paste0("<b>", title_txt, "</b>") else "",
        font = list(family = "Fredoka, sans-serif", size = 15, color = "#0F172A"),
        x = 0.5,
        xref = "paper",
        xanchor = "center",
        y = 0.96,
        yanchor = "top"
      ),
      xaxis = list(
        fixedrange = TRUE,
        automargin = TRUE,
        showline = TRUE,
        linewidth = 1.2,
        linecolor = "#CBD5E1",
        mirror = TRUE,
        gridcolor = "#E2E8F0",
        zerolinecolor = "#CBD5E1",
        tickfont = list(size = 11, color = "#475569"),
        title = list(font = list(size = 12, color = "#1E293B"), standoff = 8)
      ),
      yaxis = list(
        fixedrange = TRUE,
        automargin = TRUE,
        separatethousands = TRUE,
        showline = TRUE,
        linewidth = 1.2,
        linecolor = "#CBD5E1",
        mirror = TRUE,
        gridcolor = "#E2E8F0",
        zerolinecolor = "#CBD5E1",
        tickfont = list(size = 11, color = "#475569"),
        title = list(font = list(size = 12, color = "#1E293B"))
      ),
      hoverlabel = list(
        bgcolor = "#FFFDF7",
        bordercolor = "#1E293B",
        font = list(family = "Nunito, sans-serif", size = 12, color = "#0F172A")
      ),
      showlegend = show_legend,
      legend = list(
        orientation = "h",
        x = 0.5,
        xref = "paper",
        xanchor = "center",
        y = -0.26,
        yanchor = "top",
        bgcolor = "rgba(255, 253, 247, 0.92)",
        bordercolor = "#E2E8F0",
        borderwidth = 1,
        font = list(size = 11, color = "#1E293B"),
        title = list(text = "")
      )
    ) %>%
    config(displayModeBar = FALSE, responsive = TRUE)
  if (unified_hover) {
    p <- p %>% layout(hovermode = "x unified")
  }
  p
}

# ==============================================================================
# 1. ANTARMUKA PENGGUNA (UI)
# ==============================================================================
ui <- dashboardPage(
  title = "Foresight — Time Series Analytics",
  skin = "black",
  dashboardHeader(
    title = tags$span(
      tags$span(class = "brand-badge", `aria-hidden` = "true", icon("chart-line")),
      "Foresight"
    ),
    titleWidth = 270
  ),
  dashboardSidebar(
    width = 270,
    div(
      class = "sidebar-section",
      div(class = "sidebar-section-title", "Sumber Data"),
      fileInput(
        "file",
        "Unggah CSV atau Excel",
        accept = c(".csv", ".xlsx", ".xls"),
        buttonLabel = "Pilih File",
        placeholder = "Belum ada file..."
      ),
      actionButton(
        "btn_load_sample_sidebar",
        "Pakai Data Contoh",
        icon = icon("database"),
        class = "btn-sample btn-block-full"
      )
    ),
    div(
      class = "sidebar-section",
      div(class = "sidebar-section-title", "Pengaturan Utama"),
      uiOutput("select_y_variable"),
      selectInput(
        "freq_choice",
        "Frekuensi Data:",
        choices = c("Bulanan (12)" = 12, "Tahunan (1)" = 1, "Mingguan (52)" = 52)
      ),
      numericInput("fh", "Horizon Proyeksi (Periode):", value = 12, min = 1, max = 60)
    ),
    tags$details(
      class = "advanced-accordion",
      tags$summary(
        icon("sliders-h", style = "margin-right: 6px;"),
        "Pengaturan Lanjutan"
      ),
      div(
        class = "accordion-body",
        sliderInput(
          "train_ratio",
          "Proporsi Data Latih (%):",
          min = 50, max = 95, value = 80, step = 5
        ),
        checkboxGroupInput(
          "selected_methods",
          "Metode yang Dibandingkan:",
          choices = c(
            "SES (Rata-rata Halus)" = "SES",
            "DES (Mengikuti Tren)" = "DES",
            "TES (Tren & Musiman)" = "TES",
            "ARIMA / SARIMA" = "ARIMA"
          ),
          selected = c("SES", "DES", "TES", "ARIMA")
        ),
        checkboxInput("use_tsclean", "Rapikan lonjakan ekstrem otomatis", value = FALSE),
        checkboxInput("custom_arima", "Atur parameter ARIMA manual", value = FALSE),
        conditionalPanel(
          condition = "input.custom_arima == true",
          fluidRow(
            style = "margin: 6px 0 0 0;",
            column(4, style = "padding: 2px;", numericInput("arima_p", "p", value = 1, min = 0, max = 5, step = 1)),
            column(4, style = "padding: 2px;", numericInput("arima_d", "d", value = 1, min = 0, max = 2, step = 1)),
            column(4, style = "padding: 2px;", numericInput("arima_q", "q", value = 1, min = 0, max = 5, step = 1))
          )
        )
      )
    ),
    div(
      class = "sidebar-footer",
      actionButton(
        "btn_guide",
        "Panduan Singkat",
        icon = icon("circle-question"),
        class = "btn-guide-pop btn-block-full"
      )
    ),
    bsTooltip("file", "Unggah berkas CSV atau Excel (.xlsx/.xls) berisi data runtun waktu.", placement = "right", trigger = "hover"),
    bsTooltip("freq_choice", "Pilih periode pengulangan data: 12 untuk bulanan, 52 untuk mingguan, 1 untuk tahunan.", placement = "right", trigger = "hover"),
    bsTooltip("fh", "Jumlah periode ke depan yang ingin diproyeksikan.", placement = "right", trigger = "hover"),
    bsTooltip("use_tsclean", "Mendeteksi dan merapikan nilai ekstrem (outlier) secara otomatis sebelum pemodelan.", placement = "right", trigger = "hover"),
    bsTooltip("train_ratio", "Persentase data historis yang dipakai untuk melatih model sebelum diuji pada sisa data.", placement = "right", trigger = "hover")
  ),
  dashboardBody(
    tags$head(
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Fredoka:wght@500;600;700&family=Nunito:wght@500;600;700;800&display=swap"
      ),
      tags$script(HTML("
        (function() {
          function applyA11yNames() {
            var toggle = document.querySelector('.sidebar-toggle');
            if (toggle && !toggle.getAttribute('aria-label')) {
              toggle.setAttribute('aria-label', 'Buka atau tutup menu navigasi');
            }
            document.querySelectorAll('.modal-header .close').forEach(function(btn) {
              if (!btn.getAttribute('aria-label')) {
                btn.setAttribute('aria-label', 'Tutup panduan');
              }
            });
            document.querySelectorAll('.shiny-input-container input.form-control[readonly]').forEach(function(inp) {
              if (!inp.getAttribute('aria-label')) {
                inp.setAttribute('aria-label', 'Nama file terpilih');
              }
            });
            document.querySelectorAll('.kpi-icon i, .rec-banner-icon i').forEach(function(ico) {
              ico.setAttribute('aria-hidden', 'true');
            });
          }
          document.addEventListener('DOMContentLoaded', applyA11yNames);
          if (window.jQuery) {
            jQuery(document).on('shown.bs.modal draw.dt shiny:value', applyA11yNames);
          }
        })();
      ")),
      tags$style(HTML("
        :root {
          --ink: #1E293B;
          --ink-strong: #0F172A;
          --ink-soft: #334155;
          --canvas: #FFFBF2;
          --dot: #E5DCCB;
          --surface: #FFFFFF;
          --blue: #2563EB;
          --blue-soft: #E0F2FE;
          --yellow: #FACC15;
          --yellow-soft: #FEF9C3;
          --mint: #4ADE80;
          --mint-soft: #DCFCE7;
          --cyan: #38BDF8;
          --orange: #FB923C;
          --red: #DC2626;
          --red-soft: #FFE4E6;
          --lavender: #C4B5FD;
          --lavender-soft: #F3E8FF;
          --shadow-sm: 2px 2px 0 #1E293B;
          --shadow-md: 4px 4px 0 #1E293B;
          --shadow-lg: 6px 6px 0 #1E293B;
        }

        /* Global Dot-Grid Warm Canvas */
        html, body, .wrapper, .content-wrapper, .right-side {
          font-family: 'Nunito', -apple-system, BlinkMacSystemFont, sans-serif !important;
          background-color: var(--canvas) !important;
          background-image: radial-gradient(var(--dot) 1.25px, transparent 1.25px) !important;
          background-size: 22px 22px !important;
          color: var(--ink) !important;
          -webkit-font-smoothing: antialiased;
        }

        .content {
          padding: 20px 24px 36px 24px !important;
        }

        /* Display Typography & Tabular Numerals */
        .main-header .logo,
        .hero-title,
        .box-title,
        .nav-tabs > li > a,
        .kpi-value,
        .score-val,
        .rec-banner-title,
        .btn,
        .details-panel summary,
        .step-heading,
        .modal-title {
          font-family: 'Fredoka', 'Nunito', sans-serif !important;
          letter-spacing: 0.01em;
        }

        .kpi-value, table, .dataTables_wrapper, .score-val {
          font-variant-numeric: tabular-nums;
        }

        /* Header */
        .skin-black .main-header {
          box-shadow: none !important;
        }
        .skin-black .main-header .logo {
          background-color: var(--surface) !important;
          color: var(--ink-strong) !important;
          border-bottom: 3px solid var(--ink) !important;
          border-right: 3px solid var(--ink) !important;
          font-weight: 700 !important;
          font-size: 19px !important;
          text-align: left !important;
          padding-left: 18px !important;
          height: 52px !important;
          line-height: 52px !important;
          display: flex !important;
          align-items: center !important;
        }
        .brand-badge {
          display: inline-flex;
          align-items: center;
          justify-content: center;
          width: 30px;
          height: 30px;
          border-radius: 8px;
          background: var(--yellow);
          border: 2px solid var(--ink);
          box-shadow: var(--shadow-sm);
          color: var(--ink-strong);
          margin-right: 9px;
          font-size: 14px;
        }
        .skin-black .main-header .navbar {
          background-color: var(--surface) !important;
          border-bottom: 3px solid var(--ink) !important;
          min-height: 52px !important;
          height: 52px !important;
        }
        .skin-black .main-header .navbar .sidebar-toggle {
          color: var(--ink) !important;
          border-radius: 8px;
          margin: 6px !important;
          padding: 8px 12px !important;
          line-height: 1 !important;
          transition: background-color 0.14s ease;
        }
        .skin-black .main-header .navbar .sidebar-toggle:hover {
          background-color: var(--yellow-soft) !important;
          color: var(--ink-strong) !important;
        }

        /* Sidebar */
        .skin-black .main-sidebar, .skin-black .left-side {
          background-color: #FFFDF8 !important;
          border-right: 3px solid var(--ink) !important;
          color: var(--ink) !important;
        }
        .main-sidebar .shiny-input-container {
          padding-left: 0 !important;
          padding-right: 0 !important;
          width: 100% !important;
        }
        .main-sidebar .btn {
          margin-left: 0 !important;
          margin-right: 0 !important;
        }
        .sidebar-section {
          padding: 16px 16px 12px 16px;
          border-bottom: 2px dashed #CBD5E1;
        }
        .sidebar-section-title {
          display: inline-block;
          padding: 3px 10px;
          border-radius: 999px;
          border: 1.5px solid var(--ink);
          background: var(--blue-soft);
          font-size: 11px;
          font-weight: 800;
          text-transform: uppercase;
          letter-spacing: 0.05em;
          color: var(--ink-strong);
          margin-bottom: 10px;
        }
        .sidebar-section:nth-of-type(2) .sidebar-section-title {
          background: var(--yellow-soft);
        }
        .sidebar-footer {
          padding: 14px 16px;
        }

        /* Sidebar Accordion */
        .advanced-accordion {
          background: var(--lavender-soft);
          border: 2px solid var(--ink);
          border-radius: 14px;
          box-shadow: 3px 3px 0 var(--ink);
          margin: 14px 14px 4px 14px;
          padding: 11px 13px;
        }
        .advanced-accordion summary {
          cursor: pointer;
          font-size: 13.5px;
          font-weight: 800;
          color: var(--ink-strong);
          list-style: none;
          display: flex;
          align-items: center;
          padding: 2px 0;
          transition: color 0.14s ease;
        }
        .advanced-accordion summary:hover {
          color: var(--blue);
        }
        .advanced-accordion[open] summary {
          color: var(--ink-strong);
          margin-bottom: 12px;
          padding-bottom: 8px;
          border-bottom: 2px dashed var(--ink);
        }
        .accordion-body {
          animation: fadeSlideUp 0.2s cubic-bezier(0.16, 1, 0.3, 1);
        }

        /* Form Inputs */
        .control-label, label {
          color: var(--ink) !important;
          font-weight: 700 !important;
          font-size: 12.5px !important;
          margin-bottom: 5px;
        }
        .form-control, .selectize-input {
          background-color: var(--surface) !important;
          border: 2px solid var(--ink) !important;
          border-radius: 10px !important;
          color: var(--ink-strong) !important;
          box-shadow: 2px 2px 0 #CBD5E1 !important;
          font-size: 13.5px !important;
          font-weight: 600;
          transition: border-color 0.14s ease, box-shadow 0.14s ease;
        }
        .form-control:focus, .selectize-input.focus {
          border-color: var(--blue) !important;
          box-shadow: 0 0 0 3px rgba(37, 99, 235, 0.2) !important;
        }
        .selectize-dropdown {
          border: 2px solid var(--ink) !important;
          border-radius: 10px !important;
          box-shadow: var(--shadow-md) !important;
          background: var(--surface) !important;
          z-index: 9999 !important;
          overflow: hidden;
        }
        .selectize-dropdown .option {
          color: var(--ink-strong) !important;
          padding: 8px 12px !important;
          font-weight: 600;
        }
        .selectize-dropdown .active {
          background-color: var(--blue-soft) !important;
          color: var(--ink-strong) !important;
        }
        .irs--shiny .irs-bar {
          background: var(--blue) !important;
          border-top: 1px solid var(--ink) !important;
          border-bottom: 1px solid var(--ink) !important;
        }
        .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single {
          background-color: var(--blue) !important;
          color: #FFFFFF !important;
          font-weight: 700;
          border-radius: 6px;
        }
        .irs--shiny .irs-handle {
          background: var(--yellow) !important;
          border: 2px solid var(--ink) !important;
          box-shadow: 1px 1px 0 var(--ink);
        }
        .checkbox label, .radio label {
          font-weight: 600 !important;
          color: var(--ink) !important;
        }
        input[type='checkbox'], input[type='radio'] {
          accent-color: var(--blue);
        }
        .shiny-input-container .input-group {
          display: flex !important;
          align-items: stretch !important;
          border-radius: 10px;
          box-shadow: 2px 2px 0 #CBD5E1;
        }
        .shiny-input-container .input-group-btn {
          display: flex !important;
          width: auto !important;
          margin: 0 !important;
        }
        .input-group .btn-file {
          background-color: var(--blue) !important;
          border: 2px solid var(--ink) !important;
          border-right: none !important;
          color: #FFFFFF !important;
          border-radius: 10px 0 0 10px !important;
          box-shadow: none !important;
          transform: none !important;
          font-weight: 600 !important;
          height: 38px !important;
          padding: 0 14px !important;
          margin: 0 !important;
          display: inline-flex !important;
          align-items: center !important;
          justify-content: center !important;
          line-height: 1 !important;
          white-space: nowrap;
        }
        .input-group .btn-file:hover {
          background-color: #1D4ED8 !important;
          box-shadow: none !important;
          transform: none !important;
        }
        .input-group .btn-file:active {
          box-shadow: none !important;
          transform: none !important;
        }
        .input-group .form-control {
          flex: 1 1 auto !important;
          min-width: 0 !important;
          height: 38px !important;
          padding: 0 12px !important;
          margin: 0 !important;
          border-radius: 0 10px 10px 0 !important;
          box-shadow: none !important;
        }

        /* Colorful Tactile Cartoon Buttons */
        .btn {
          border: 2px solid var(--ink) !important;
          border-radius: 12px !important;
          font-weight: 600 !important;
          font-size: 13.5px !important;
          padding: 8px 15px !important;
          box-shadow: 3px 3px 0 var(--ink) !important;
          transition: transform 0.14s cubic-bezier(0.34, 1.56, 0.64, 1), box-shadow 0.14s ease, background-color 0.12s ease !important;
        }
        .btn:hover {
          transform: translateY(-1px);
          box-shadow: 3px 4px 0 var(--ink) !important;
        }
        .btn:active {
          transform: translate(2px, 2px);
          box-shadow: 1px 1px 0 var(--ink) !important;
        }
        .btn-block-full {
          width: 100%;
          display: block;
        }
        .sidebar-section .btn-block-full,
        .sidebar-footer .btn-block-full {
          width: calc(100% - 4px) !important;
        }
        .btn-default, .btn-neutral-pop, .btn.btn-neutral-pop {
          background-color: var(--surface) !important;
          color: var(--ink-strong) !important;
        }
        .btn-default:hover, .btn-neutral-pop:hover, .btn.btn-neutral-pop:hover {
          background-color: #F1F5F9 !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-upload-pop {
          background-color: var(--blue) !important;
          color: #FFFFFF !important;
        }
        .btn.btn-upload-pop:hover {
          background-color: #1D4ED8 !important;
          color: #FFFFFF !important;
        }
        .btn.btn-sample {
          background-color: var(--yellow) !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-sample:hover {
          background-color: #EAB308 !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-add-pop {
          background-color: var(--mint) !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-add-pop:hover {
          background-color: #22C55E !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-danger-pop {
          background-color: var(--red) !important;
          color: #FFFFFF !important;
        }
        .btn.btn-danger-pop:hover {
          background-color: #B91C1C !important;
          color: #FFFFFF !important;
        }
        .btn.btn-download-pop {
          background-color: var(--cyan) !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-download-pop:hover {
          background-color: #0EA5E9 !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-shock-pop {
          background-color: var(--orange) !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-shock-pop:hover {
          background-color: #F97316 !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-guide-pop {
          background-color: var(--lavender) !important;
          color: var(--ink-strong) !important;
        }
        .btn.btn-guide-pop:hover {
          background-color: #A78BFA !important;
          color: var(--ink-strong) !important;
        }

        /* Focus Visibility */
        .btn:focus-visible,
        button:focus-visible,
        a:focus-visible,
        summary:focus-visible,
        .form-control:focus-visible,
        input:focus-visible,
        .paginate_button:focus-visible {
          outline: 3px solid var(--blue) !important;
          outline-offset: 2px !important;
        }

        /* Cards / Boxes */
        .box, .clean-card {
          background-color: var(--surface) !important;
          border: 2.5px solid var(--ink) !important;
          border-radius: 16px !important;
          box-shadow: var(--shadow-md) !important;
          margin-bottom: 18px !important;
          overflow: visible !important;
        }
        .box-header {
          background-color: #FEFCE8 !important;
          border-bottom: 2px solid var(--ink) !important;
          border-radius: 13px 13px 0 0 !important;
          padding: 13px 18px !important;
        }
        .box-header .box-title {
          font-size: 16px !important;
          font-weight: 700 !important;
          color: var(--ink-strong) !important;
        }
        .box-body {
          padding: 18px !important;
          overflow: visible !important;
        }

        /* Tabs */
        .nav-tabs-custom {
          background: transparent !important;
          box-shadow: none !important;
          border: none !important;
        }
        .nav-tabs-custom > .nav-tabs {
          border-bottom: none !important;
          margin-bottom: 18px !important;
          background: transparent !important;
          display: flex;
          flex-wrap: wrap;
          gap: 8px;
        }
        .nav-tabs-custom > .nav-tabs > li {
          margin-bottom: 0 !important;
          border-top: none !important;
        }
        .nav-tabs-custom > .nav-tabs > li > a {
          color: var(--ink) !important;
          font-weight: 600 !important;
          font-size: 14px !important;
          padding: 10px 16px !important;
          border: 2px solid var(--ink) !important;
          border-radius: 12px !important;
          background: var(--surface) !important;
          box-shadow: var(--shadow-sm) !important;
          transition: transform 0.14s ease, box-shadow 0.14s ease, background-color 0.14s ease !important;
        }
        .nav-tabs-custom > .nav-tabs > li > a:hover {
          background-color: #F1F5F9 !important;
          box-shadow: 3px 3px 0 var(--ink) !important;
        }
        .nav-tabs-custom > .nav-tabs > li.active {
          border-top: none !important;
        }
        .nav-tabs-custom > .nav-tabs > li.active > a {
          color: var(--ink-strong) !important;
          box-shadow: 3px 3px 0 var(--ink) !important;
        }
        .nav-tabs-custom > .nav-tabs > li:nth-child(1).active > a {
          background-color: #BAE6FD !important;
        }
        .nav-tabs-custom > .nav-tabs > li:nth-child(2).active > a {
          background-color: #FEF08A !important;
        }
        .nav-tabs-custom > .nav-tabs > li:nth-child(3).active > a {
          background-color: #BBF7D0 !important;
        }
        .nav-tabs-custom > .nav-tabs > li:nth-child(4).active > a {
          background-color: #E9D5FF !important;
        }
        .nav-tabs-custom > .tab-content {
          background: transparent !important;
          padding: 0 !important;
        }
        .tab-pane.active {
          animation: fadeSlideUp 0.22s cubic-bezier(0.16, 1, 0.3, 1);
        }

        @keyframes fadeSlideUp {
          from {
            opacity: 0;
            transform: translateY(6px);
          }
          to {
            opacity: 1;
            transform: translateY(0);
          }
        }

        /* Custom KPI Tiles */
        .kpi-grid {
          display: grid;
          grid-template-columns: repeat(3, minmax(0, 1fr));
          gap: 12px;
          margin-bottom: 18px;
        }
        @media (max-width: 1024px) {
          .kpi-grid { grid-template-columns: 1fr; }
        }
        .kpi-tile {
          background: var(--surface);
          border: 2.5px solid var(--ink);
          border-radius: 16px;
          padding: 16px 18px;
          display: flex;
          align-items: center;
          justify-content: space-between;
          gap: 12px;
          min-width: 0;
          box-shadow: var(--shadow-md);
          transition: transform 0.16s cubic-bezier(0.34, 1.56, 0.64, 1), box-shadow 0.16s ease;
        }
        .kpi-tile:nth-child(1) { background: var(--blue-soft); }
        .kpi-tile:nth-child(2) { background: var(--yellow-soft); }
        .kpi-tile:nth-child(3) { background: var(--mint-soft); }
        .kpi-tile:hover {
          transform: translate(-1px, -2px);
          box-shadow: 5px 6px 0 var(--ink);
        }
        .kpi-label {
          font-size: 11.5px;
          font-weight: 800;
          color: var(--ink-soft);
          text-transform: uppercase;
          letter-spacing: 0.04em;
          margin-bottom: 4px;
          overflow-wrap: anywhere;
        }
        .kpi-value {
          font-size: 22px;
          font-weight: 700;
          color: var(--ink-strong);
        }
        .kpi-icon {
          width: 44px;
          height: 44px;
          flex-shrink: 0;
          border-radius: 12px;
          border: 2px solid var(--ink);
          box-shadow: var(--shadow-sm);
          color: var(--ink-strong);
          display: flex;
          align-items: center;
          justify-content: center;
          font-size: 17px;
        }
        .kpi-tile:nth-child(1) .kpi-icon { background: var(--cyan); }
        .kpi-tile:nth-child(2) .kpi-icon { background: var(--yellow); }
        .kpi-tile:nth-child(3) .kpi-icon { background: var(--mint); }

        /* Hero Empty State */
        .hero-card {
          background: var(--surface);
          border: 3px solid var(--ink);
          border-radius: 22px;
          padding: 36px 34px;
          max-width: 960px;
          margin: 14px auto;
          box-shadow: 7px 7px 0 var(--ink);
          animation: fadeSlideUp 0.25s cubic-bezier(0.16, 1, 0.3, 1);
        }
        .hero-badge {
          display: inline-flex;
          align-items: center;
          gap: 6px;
          font-size: 12px;
          font-weight: 800;
          color: var(--ink-strong);
          background: var(--yellow-soft);
          border: 2px solid var(--ink);
          box-shadow: var(--shadow-sm);
          padding: 4px 12px;
          border-radius: 999px;
          margin-bottom: 14px;
        }
        .hero-title {
          font-size: 28px;
          font-weight: 700;
          color: var(--ink-strong);
          margin: 0 0 8px 0;
        }
        .hero-subtitle {
          font-size: 15px;
          color: var(--ink-soft);
          font-weight: 600;
          margin: 0 0 24px 0;
          max-width: 620px;
          line-height: 1.6;
        }
        .hero-actions {
          display: flex;
          flex-wrap: wrap;
          gap: 12px;
          margin-bottom: 30px;
        }
        .step-grid {
          display: grid;
          grid-template-columns: repeat(3, minmax(0, 1fr));
          gap: 14px;
          border-top: 2px dashed #CBD5E1;
          padding-top: 24px;
        }
        @media (max-width: 768px) {
          .step-grid { grid-template-columns: 1fr; }
        }
        .step-item {
          border: 2px solid var(--ink);
          border-radius: 14px;
          box-shadow: 3px 3px 0 var(--ink);
          padding: 16px;
        }
        .step-item:nth-child(1) { background: var(--blue-soft); }
        .step-item:nth-child(2) { background: var(--yellow-soft); }
        .step-item:nth-child(3) { background: var(--mint-soft); }
        .step-num {
          display: inline-block;
          background: var(--surface);
          border: 1.5px solid var(--ink);
          border-radius: 999px;
          padding: 2px 9px;
          font-size: 11px;
          font-weight: 800;
          color: var(--ink-strong);
          text-transform: uppercase;
          letter-spacing: 0.04em;
          margin-bottom: 8px;
        }
        .step-heading {
          font-size: 15px;
          font-weight: 700;
          color: var(--ink-strong);
          margin: 0 0 4px 0;
        }
        .step-desc {
          font-size: 13px;
          color: var(--ink-soft);
          font-weight: 600;
          margin: 0;
          line-height: 1.5;
        }

        /* Model Score Cards */
        .score-grid {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(195px, 1fr));
          gap: 12px;
          margin-bottom: 18px;
        }
        .score-card {
          background: var(--surface);
          border: 2.5px solid var(--ink);
          border-radius: 16px;
          padding: 16px;
          position: relative;
          box-shadow: var(--shadow-md);
          transition: transform 0.16s cubic-bezier(0.34, 1.56, 0.64, 1), box-shadow 0.16s ease;
        }
        .score-card:hover {
          transform: translate(-1px, -2px);
          box-shadow: 5px 6px 0 var(--ink);
        }
        .score-card.is-best {
          background: var(--mint-soft);
        }
        .score-badge {
          display: inline-block;
          font-size: 11px;
          font-weight: 800;
          color: var(--ink-strong);
          background: var(--yellow);
          border: 1.5px solid var(--ink);
          padding: 2px 9px;
          border-radius: 999px;
          margin-bottom: 8px;
        }
        .score-name {
          font-size: 13.5px;
          font-weight: 800;
          color: var(--ink-strong);
          margin-bottom: 4px;
        }
        .score-val {
          font-size: 24px;
          font-weight: 700;
          color: var(--ink-strong);
        }
        .score-sub {
          font-size: 12px;
          color: var(--ink-soft);
          font-weight: 600;
          margin-top: 4px;
        }

        /* Recommendation Banner */
        .rec-banner {
          background: var(--yellow-soft);
          border: 2.5px solid var(--ink);
          border-radius: 16px;
          box-shadow: 5px 5px 0 var(--ink);
          padding: 16px 20px;
          margin-bottom: 18px;
          display: flex;
          align-items: flex-start;
          gap: 14px;
        }
        .rec-banner-icon {
          width: 40px;
          height: 40px;
          flex-shrink: 0;
          border-radius: 999px;
          background: var(--mint);
          border: 2px solid var(--ink);
          box-shadow: var(--shadow-sm);
          color: var(--ink-strong);
          font-size: 17px;
          display: flex;
          align-items: center;
          justify-content: center;
        }
        .rec-banner-title {
          font-size: 16px;
          font-weight: 700;
          color: var(--ink-strong);
          margin-bottom: 4px;
        }
        .rec-banner-text {
          font-size: 13.5px;
          color: var(--ink);
          font-weight: 600;
          line-height: 1.55;
          margin: 0;
        }

        /* Collapsible Details Panel */
        .details-panel {
          background: var(--surface);
          border: 2.5px solid var(--ink);
          border-radius: 16px;
          box-shadow: var(--shadow-md);
          padding: 0;
          margin-top: 16px;
          overflow: visible;
        }
        .details-panel summary {
          cursor: pointer;
          font-size: 14.5px;
          font-weight: 700;
          color: var(--ink-strong);
          background: var(--lavender-soft);
          padding: 14px 18px;
          border-radius: 13px;
          list-style: none;
          display: flex;
          align-items: center;
          justify-content: space-between;
          transition: background-color 0.14s ease;
        }
        .details-panel summary:hover {
          background: #E9D5FF;
        }
        .details-panel[open] summary {
          border-radius: 13px 13px 0 0;
          border-bottom: 2px solid var(--ink);
        }
        .details-body {
          padding: 18px;
        }

        /* Status Cards */
        .status-card {
          border-radius: 14px;
          padding: 16px 18px;
          border: 2.5px solid var(--ink);
          border-left-width: 6px;
          box-shadow: 3px 3px 0 var(--ink);
          margin-top: 12px;
        }
        .status-card.ok {
          background: var(--mint-soft);
          border-left-color: #16A34A;
          color: #14532D;
        }
        .status-card.warn {
          background: var(--yellow-soft);
          border-left-color: #D97706;
          color: #713F12;
        }
        .status-card.bad {
          background: var(--red-soft);
          border-left-color: #E11D48;
          color: #881337;
        }

        /* DT & Standard Tables */
        table.dataTable thead th {
          background-color: var(--blue-soft) !important;
          color: var(--ink-strong) !important;
          border-bottom: 2px solid var(--ink) !important;
          font-weight: 800 !important;
          font-size: 12.5px !important;
        }
        table.dataTable tbody tr:nth-child(even) {
          background-color: var(--canvas) !important;
        }
        table.dataTable tbody td {
          color: var(--ink) !important;
          font-size: 13px !important;
          font-weight: 600;
        }
        .dataTables_wrapper .dataTables_paginate .paginate_button {
          border: 1.5px solid var(--ink) !important;
          border-radius: 8px !important;
          background: var(--surface) !important;
          color: var(--ink-strong) !important;
          font-weight: 700 !important;
          margin: 0 2px !important;
        }
        .dataTables_wrapper .dataTables_paginate .paginate_button.current,
        .dataTables_wrapper .dataTables_paginate .paginate_button.current:hover {
          background: var(--yellow) !important;
          color: var(--ink-strong) !important;
          border: 2px solid var(--ink) !important;
          box-shadow: 1px 1px 0 var(--ink);
        }
        .table > thead > tr > th {
          background-color: var(--blue-soft);
          color: var(--ink-strong);
          font-weight: 800;
          font-size: 12.5px;
          border-bottom: 2px solid var(--ink);
        }
        .table > tbody > tr > td {
          color: var(--ink);
          font-size: 13px;
          font-weight: 600;
          border-top: 1px solid #CBD5E1;
        }

        /* Modal & Notifications */
        .modal-content {
          border: 3px solid var(--ink) !important;
          border-radius: 18px !important;
          box-shadow: 7px 7px 0 var(--ink) !important;
          overflow: hidden;
        }
        .modal-header {
          background: var(--blue-soft) !important;
          border-bottom: 2px solid var(--ink) !important;
        }
        .modal-footer {
          background: #FFFDF8 !important;
          border-top: 2px solid var(--ink) !important;
        }
        .shiny-notification {
          background-color: var(--yellow-soft) !important;
          border: 2px solid var(--ink) !important;
          border-radius: 12px !important;
          box-shadow: 4px 4px 0 var(--ink) !important;
          color: var(--ink-strong) !important;
          font-weight: 700 !important;
          opacity: 1 !important;
        }

        /* Legend Hint Pills */
        .hint-pill {
          display: inline-block;
          font-size: 12px;
          font-weight: 700;
          color: var(--ink);
          background: #F8FAFC;
          border: 1.5px solid var(--ink);
          padding: 4px 12px;
          border-radius: 999px;
          margin-right: 6px;
          margin-top: 6px;
        }

        /* Helper text */
        .muted-note {
          font-size: 13px;
          color: var(--ink-soft);
          font-weight: 600;
          line-height: 1.5;
        }

        /* Centered & Framed Charts */
        .shiny-plot-output,
        .plotly.html-widget {
          width: 100% !important;
          margin-left: auto !important;
          margin-right: auto !important;
          display: block !important;
        }
        .shiny-plot-output img {
          display: block;
          margin: 0 auto;
          max-width: 100%;
          border-radius: 12px;
        }
        .plotly .main-svg {
          border-radius: 12px;
        }

        /* Reduced Motion */
        @media (prefers-reduced-motion: reduce) {
          .btn,
          .kpi-tile,
          .score-card,
          .tab-pane.active,
          .accordion-body,
          .hero-card,
          .nav-tabs-custom > .nav-tabs > li > a,
          .details-panel summary,
          .advanced-accordion summary,
          .sidebar-toggle,
          .form-control,
          .selectize-input {
            transition: none !important;
            animation: none !important;
          }
        }
      "))
    ),
    uiOutput("main_content_ui")
  )
)

# ==============================================================================
# 2. LOGIKA PEMROSESAN (SERVER)
# ==============================================================================
server <- function(input, output, session) {

  v <- reactiveValues(data = NULL, original_backup = NULL, raw_data = NULL, data_source_label = NULL)

  # Muat data contoh dari Hero atau Sidebar
  load_sample_data <- function() {
    df <- get_sample_dataset()
    v$data <- df
    v$original_backup <- df
    v$raw_data <- df
    v$data_source_label <- "Data Contoh (Penjualan & Pengunjung 2022–2025)"
    showNotification("Data contoh berhasil dimuat.", type = "message", duration = 3)
  }

  observeEvent(input$btn_load_sample_sidebar, { load_sample_data() })
  observeEvent(input$btn_load_sample_hero, { load_sample_data() })

  # Panduan Singkat (opsional via tombol sidebar)
  observeEvent(input$btn_guide, {
    showModal(modalDialog(
      title = tags$div(
        style = "display: flex; align-items: center; gap: 8px; font-weight: 700; color: #0F172A;",
        icon("circle-question", style = "color: #2563EB;"),
        "Panduan Singkat Foresight"
      ),
      easyClose = TRUE,
      footer = modalButton("Tutup"),
      size = "m",
      HTML("
        <div style='font-size: 14px; line-height: 1.65; color: #334155;'>
          <p>Foresight membantu Anda membaca pola data historis dan memproyeksikan angka ke masa depan tanpa perlu menulis kode.</p>
          <ol style='padding-left: 18px;'>
            <li style='margin-bottom: 8px;'><b>Siapkan Data:</b> Unggah file CSV/Excel atau klik <i>Pakai Data Contoh</i> di sidebar.</li>
            <li style='margin-bottom: 8px;'><b>Tinjau Pola:</b> Buka tab <i>Data & Pola</i> untuk mengecek atau mengedit angka, mencoba skenario lonjakan/penurunan, serta melihat tren dan musiman.</li>
            <li style='margin-bottom: 8px;'><b>Pilih Model Terbaik:</b> Tab <i>Perbandingan Model</i> otomatis menguji beberapa metode dan merekomendasikan yang paling akurat.</li>
            <li style='margin-bottom: 8px;'><b>Proyeksi & Target:</b> Tab <i>Proyeksi & Target</i> menampilkan perkiraan ke depan dan menilai apakah target Anda realistis.</li>
          </ol>
        </div>
      ")
    ))
  })

  # Render UI Utama: Hero Empty State vs 4 Tab Terstruktur
  output$main_content_ui <- renderUI({
    if (is.null(v$data)) {
      div(
        class = "hero-card",
        div(class = "hero-badge", icon("bolt"), "Analisis & Proyeksi Runtun Waktu"),
        h1(class = "hero-title", "Pahami pola data masa lalu, proyeksikan masa depan."),
        p(class = "hero-subtitle",
          "Unggah data historis Anda dalam format CSV atau Excel, atau langsung coba menggunakan dataset contoh untuk melihat perbandingan akurasi model dan proyeksi masa depan."),
        div(
          class = "hero-actions",
          tags$button(
            type = "button",
            class = "btn btn-upload-pop",
            onclick = "document.getElementById('file').click();",
            icon("upload", style = "margin-right: 6px;"),
            "Unggah File (CSV / Excel)"
          ),
          actionButton(
            "btn_load_sample_hero",
            "Coba Data Contoh",
            icon = icon("play", style = "margin-right: 4px;"),
            class = "btn-sample"
          )
        ),
        div(
          class = "step-grid",
          div(
            class = "step-item",
            div(class = "step-num", "Langkah 1"),
            h4(class = "step-heading", "Masukkan Data"),
            p(class = "step-desc", "Gunakan tabel dengan kolom Tahun, Bulan, dan variabel angka yang ingin dianalisis.")
          ),
          div(
            class = "step-item",
            div(class = "step-num", "Langkah 2"),
            h4(class = "step-heading", "Bandingkan Model"),
            p(class = "step-desc", "Sistem menguji 4 metode peramalan sekaligus dan memilih yang error-nya paling kecil.")
          ),
          div(
            class = "step-item",
            div(class = "step-num", "Langkah 3"),
            h4(class = "step-heading", "Proyeksi & Simulasi"),
            p(class = "step-desc", "Lihat perkiraan periode mendatang, rentang keyakinan, serta simulasi pencapaian target.")
          )
        )
      )
    } else {
      tabBox(
        width = 12,
        # ======================================================================
        # TAB 1: DATA & POLA
        # ======================================================================
        tabPanel(
          title = tagList(icon("table", style = "margin-right: 6px;"), "Data & Pola"),
          uiOutput("kpi_overview"),
          fluidRow(
            box(
              title = "Editor Data (Klik 2x sel untuk ubah nilai)",
              width = 7,
              solidHeader = FALSE,
              DTOutput("table_clean"),
              div(
                style = "margin-top: 14px; display: flex; flex-wrap: wrap; gap: 8px;",
                actionButton("btn_add", "Tambah Baris", icon = icon("plus"), class = "btn-add-pop"),
                actionButton("btn_del", "Hapus Baris", icon = icon("trash"), class = "btn-danger-pop"),
                actionButton("reset_data", "Reset Awal", icon = icon("rotate-left"), class = "btn-neutral-pop"),
                downloadButton("download_data", "Unduh CSV", class = "btn-download-pop")
              )
            ),
            box(
              title = "Simulasi Skenario (Shock)",
              width = 5,
              solidHeader = FALSE,
              p(class = "muted-note", "Uji dampak perubahan mendadak (misal promo besar atau penurunan drastis) pada beberapa periode terakhir."),
              numericInput("shock_val", "Besaran Perubahan (negatif = turun):", value = -300),
              uiOutput("shock_context"),
              numericInput("shock_duration", "Durasi Efek (Periode Terakhir):", value = 3, min = 1),
              div(
                style = "display: flex; flex-wrap: wrap; gap: 8px; margin-top: 10px;",
                actionButton("btn_shock", "Terapkan Simulasi", icon = icon("bolt"), class = "btn-shock-pop"),
                actionButton("btn_reset_shock", "Kembalikan", icon = icon("undo"), class = "btn-neutral-pop")
              )
            )
          ),
          fluidRow(
            box(
              title = "Pola Dasar Data (Tren & Musiman)",
              width = 12,
              solidHeader = FALSE,
              p(class = "muted-note", "Grafik ini memisahkan data menjadi arah jangka panjang (Trend), pola berulang tiap siklus (Seasonal), dan fluktuasi acak (Remainder)."),
              withSpinner(plotOutput("decomp_plot", height = "380px"), type = 6, color = "#2563EB")
            )
          )
        ),

        # ======================================================================
        # TAB 2: PERBANDINGAN MODEL
        # ======================================================================
        tabPanel(
          title = tagList(icon("scale-balanced", style = "margin-right: 6px;"), "Perbandingan Model"),
          uiOutput("kesimpulan_global"),
          uiOutput("kpi_cards"),
          fluidRow(
            box(
              title = "Grafik Uji Akurasi (Data Historis vs Prediksi Model)",
              width = 12,
              solidHeader = FALSE,
              p(class = "muted-note", "Garis oranye adalah data aktual yang disisihkan untuk ujian. Semakin dekat garis model mengikuti garis oranye, semakin akurat model tersebut."),
              withSpinner(plotlyOutput("comparison_plot", height = "430px"), type = 6, color = "#2563EB")
            )
          ),
          tags$details(
            class = "details-panel",
            tags$summary(
              tags$span(icon("chart-simple", style = "margin-right: 8px; color: #6D28D9;"), "Detail Statistik & Kriteria Akademik (Opsional)"),
              tags$span(style = "font-size: 12px; color: #334155; font-weight: 700;", "Klik untuk buka/tutup")
            ),
            div(
              class = "details-body",
              fluidRow(
                column(
                  width = 5,
                  h5(style = "font-weight: 700; margin-top: 0;", "Tabel Error Pengujian"),
                  tableOutput("accuracy_table"),
                  downloadButton("download_forecast", "Unduh Hasil Uji (CSV)", class = "btn-download-pop")
                ),
                column(
                  width = 7,
                  withSpinner(plotlyOutput("accuracy_bar_plot", height = "250px"), type = 6, color = "#2563EB")
                )
              ),
              hr(style = "border-color: #CBD5E1;"),
              h5(style = "font-weight: 700;", "Ringkasan Karakteristik Tiap Metode"),
              htmlOutput("kesimpulan_individual"),
              hr(style = "border-color: #CBD5E1;"),
              h5(style = "font-weight: 700;", "Kriteria Seleksi Model (AIC / BIC)"),
              tableOutput("model_info_table"),
              p(class = "muted-note", "Nilai AIC/BIC yang lebih kecil menunjukkan keseimbangan paling efisien antara kecocokan model dan kompleksitasnya.")
            )
          )
        ),

        # ======================================================================
        # TAB 3: PROYEKSI & TARGET
        # ======================================================================
        tabPanel(
          title = tagList(icon("arrow-trend-up", style = "margin-right: 6px;"), "Proyeksi & Target"),
          fluidRow(
            box(
              title = "Proyeksi Masa Depan (Seluruh Data Historis)",
              width = 12,
              solidHeader = FALSE,
              withSpinner(plotlyOutput("future_plot", height = "440px"), type = 6, color = "#2563EB"),
              div(
                style = "margin-top: 8px;",
                span(class = "hint-pill", icon("square", style = "color: rgba(37, 99, 235, 0.36); margin-right: 4px;"), "Area gelap: rentang perkiraan paling mungkin (80%)"),
                span(class = "hint-pill", icon("square", style = "color: rgba(37, 99, 235, 0.18); margin-right: 4px;"), "Area terang: batas skenario ekstrem (95%)")
              )
            )
          ),
          fluidRow(
            box(
              title = "Simulator Target (Goal Seeking)",
              width = 12,
              solidHeader = FALSE,
              p(class = "muted-note", "Masukkan angka target yang ingin dicapai untuk melihat seberapa realistis target tersebut dibanding tren historis dan proyeksi model."),
              fluidRow(
                column(4, uiOutput("goal_seeking_inputs")),
                column(8, uiOutput("goal_seeking_results"))
              )
            )
          ),
          fluidRow(
            box(
              title = "Tabel Angka Proyeksi",
              width = 12,
              solidHeader = FALSE,
              DTOutput("future_table"),
              div(
                style = "margin-top: 14px;",
                downloadButton("download_future_csv", "Unduh Tabel Proyeksi (CSV)", class = "btn-download-pop")
              )
            )
          )
        ),

        # ======================================================================
        # TAB 4: UJI KELAYAKAN (LANJUTAN)
        # ======================================================================
        tabPanel(
          title = tagList(icon("stethoscope", style = "margin-right: 6px;"), "Uji Kelayakan (Lanjutan)"),
          uiOutput("feasibility_overview"),
          fluidRow(
            box(
              title = "1. Uji Kestabilan Data (Stasioneritas / ADF Test)",
              width = 12,
              solidHeader = FALSE,
              p(class = "muted-note", "Memeriksa apakah rata-rata dan fluktuasi data sudah stabil dari waktu ke waktu. Jika belum stabil, coba lihat mode Differencing (d=1 atau d=2)."),
              radioButtons(
                "plot_diff_choice",
                "Mode Data:",
                choices = c("Data Asli (d=0)" = 0, "Selisih ke-1 (d=1)" = 1, "Selisih ke-2 (d=2)" = 2),
                inline = TRUE
              ),
              withSpinner(plotOutput("preview_diff_plot", height = "260px"), type = 6, color = "#2563EB"),
              uiOutput("adf_preview_test")
            )
          ),
          fluidRow(
            box(
              title = "2. Pemeriksaan Sisaan Model (Residuals & Ljung-Box)",
              width = 12,
              solidHeader = FALSE,
              p(class = "muted-note", "Model yang sehat menyisakan error acak (white noise) tanpa pola yang tertinggal."),
              selectInput(
                "diag_model_choice",
                "Pilih Model untuk Diperiksa:",
                choices = c("SES" = "SES", "DES (Holt's)" = "DES", "TES (Holt-Winters)" = "TES", "ARIMA / SARIMA" = "ARIMA"),
                width = "280px"
              ),
              uiOutput("ljung_box_result"),
              br(),
              fluidRow(
                column(6, withSpinner(plotOutput("acf_plot", height = "260px"), type = 6, color = "#2563EB")),
                column(6, withSpinner(plotOutput("pacf_plot", height = "260px"), type = 6, color = "#2563EB"))
              )
            )
          )
        )
      )
    }
  })

  # ============================================================================
  # PIPELINE PARSING UNIVERSAL (CSV / EXCEL)
  # ============================================================================
  observeEvent(input$file, {
    req(input$file)

    tryCatch({
      ext <- tolower(tools::file_ext(input$file$name))

      if (isTRUE(ext == "csv")) {
        first_line <- readLines(input$file$datapath, n = 1, warn = FALSE)
        sep_char <- if (!is.na(first_line) && length(first_line) > 0 && isTRUE(grepl(";", first_line))) ";" else ","
        raw <- read.csv(input$file$datapath, sep = sep_char, header = FALSE, stringsAsFactors = FALSE)
      } else if (isTRUE(ext %in% c("xlsx", "xls"))) {
        raw <- as.data.frame(read_excel(input$file$datapath, col_names = FALSE))
      } else {
        showNotification("Format file tidak didukung. Gunakan CSV atau Excel.", type = "error")
        return(NULL)
      }

      if (is.null(raw) || isTRUE(nrow(raw) == 0) || isTRUE(ncol(raw) == 0)) {
        showNotification("Berkas kosong atau tidak memiliki data.", type = "error")
        return(NULL)
      }

      months_indo <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni",
                       "Juli", "Agustus", "September", "Oktober", "November", "Desember")

      layout_type <- "vertical"
      horizontal_row_idx <- NULL

      for (i in 1:min(10, nrow(raw))) {
        row_vals <- as.character(raw[i, ])
        if (sum(row_vals %in% months_indo, na.rm = TRUE) > 3) {
          layout_type <- "horizontal"
          horizontal_row_idx <- i
          break
        }
      }

      if (isTRUE(layout_type == "horizontal")) {
        req(horizontal_row_idx)
        month_row <- as.character(raw[horizontal_row_idx, ])
        valid_time_cols <- which(month_row %in% months_indo)

        if (length(valid_time_cols) == 0) {
          stop("Tidak menemukan nama bulan Bahasa Indonesia di baris horizontal.")
        }

        year_row_idx <- max(1, horizontal_row_idx - 1)
        year_row <- as.character(raw[year_row_idx, ])

        base_year <- "2025"
        for (r in 1:horizontal_row_idx) {
          for (c in 1:ncol(raw)) {
            cell_val <- as.character(raw[r, c])
            if (!is.na(cell_val)) {
              cell_clean <- gsub("[^0-9]", "", cell_val)
              if (isTRUE(nchar(cell_clean) == 4)) { base_year <- cell_clean; break }
            }
          }
        }

        calculated_years <- rep(base_year, length(year_row))
        current_running_year <- base_year
        for (c_idx in seq_along(year_row)) {
          cell_val <- year_row[c_idx]
          if (!is.na(cell_val)) {
            cell_clean <- gsub("[^0-9]", "", cell_val)
            if (isTRUE(nchar(cell_clean) == 4)) { current_running_year <- cell_clean }
          }
          calculated_years[c_idx] <- current_running_year
        }

        cat_names <- c()
        for (r_idx in (horizontal_row_idx + 1):nrow(raw)) {
          cat_name <- trimws(as.character(raw[r_idx, 1]))
          if (!is.na(cat_name) && length(cat_name) > 0 && cat_name != "" &&
              !isTRUE(grepl("TOTAL", toupper(cat_name))) && !isTRUE(grepl("SUMBER", toupper(cat_name)))) {
            cat_names <- c(cat_names, cat_name)
          }
        }
        cat_names <- unique(cat_names)

        if (length(cat_names) == 0) {
          stop("Tidak mendeteksi nama variabel pada kolom pertama.")
        }

        df_final <- data.frame(matrix(0, nrow = length(valid_time_cols), ncol = (2 + length(cat_names))), check.names = FALSE)
        colnames(df_final) <- c("Tahun", "Bulan", cat_names)

        for (i in seq_along(valid_time_cols)) {
          m_idx <- valid_time_cols[i]
          df_final[i, "Tahun"] <- as.character(calculated_years[m_idx])
          df_final[i, "Bulan"] <- as.character(month_row[m_idx])

          for (r_idx in (horizontal_row_idx + 1):nrow(raw)) {
            cat_name <- trimws(as.character(raw[r_idx, 1]))
            if (!is.na(cat_name) && isTRUE(cat_name %in% cat_names)) {
              val_raw <- as.character(raw[r_idx, m_idx])
              val_clean <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", val_raw)))
              if (is.na(val_clean)) val_clean <- 0
              df_final[i, cat_name] <- val_clean
            }
          }
        }

        month_order <- match(df_final$Bulan, months_indo)
        df_final <- df_final[order(as.numeric(df_final$Tahun), month_order), ]
        rownames(df_final) <- NULL

      } else {
        if (any(isTRUE(grepl("Tahun", raw[1, ]))) || any(isTRUE(grepl("Bulan", raw[1, ])))) {
          header_row <- as.character(raw[1, ])
          df_final <- raw[2:nrow(raw), , drop = FALSE]
        } else {
          header_row <- as.character(raw[2, ])
          is_header_empty <- length(header_row) < 2 || is.na(header_row[2]) || isTRUE(header_row[2] == "")
          if (is_header_empty) {
            header_row <- as.character(raw[1, ])
            df_final <- raw[4:nrow(raw), , drop = FALSE]
          } else {
            df_final <- raw[4:nrow(raw), , drop = FALSE]
          }
        }

        col_count <- min(length(header_row), ncol(df_final))
        colnames(df_final)[1:col_count] <- header_row[1:col_count]
        colnames(df_final)[1:2] <- c("Tahun", "Bulan")

        df_final <- df_final[!is.na(df_final$Bulan) & df_final$Bulan != "", , drop = FALSE]
        df_final <- df_final[!is.na(df_final$Tahun) & !isTRUE(grepl("Sumber", df_final$Tahun)), , drop = FALSE]

        tahun_vector <- df_final$Tahun
        if (length(tahun_vector) >= 2) {
          for (i in 2:length(tahun_vector)) {
            if (is.na(tahun_vector[i]) || isTRUE(trimws(tahun_vector[i]) == "")) {
              tahun_vector[i] <- tahun_vector[i - 1]
            }
          }
        }
        df_final$Tahun <- as.character(tahun_vector)

        if (ncol(df_final) >= 3) {
          for (c in 3:ncol(df_final)) {
            df_final[, c] <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(df_final[, c]))))
          }
        }
      }

      if (ncol(df_final) >= 3) {
        for (c in 3:ncol(df_final)) {
          if (any(is.na(df_final[, c]))) df_final[is.na(df_final[, c]), c] <- 0
        }
      }

      v$data <- df_final
      v$original_backup <- df_final
      v$raw_data <- df_final
      v$data_source_label <- input$file$name
      showNotification(paste("Berhasil memuat:", input$file$name), type = "message", duration = 3)

    }, error = function(e) {
      showNotification(
        paste("Struktur data tidak dikenali. Pastikan tabel memiliki kolom Tahun, Bulan, dan Variabel. Detail:", e$message),
        type = "error",
        duration = 8
      )
      return(NULL)
    })
  })

  # Dropdown Variabel Dinamis
  output$select_y_variable <- renderUI({
    req(v$data)
    if (ncol(v$data) < 3) return(NULL)
    kolom_tersedia <- colnames(v$data)[3:ncol(v$data)]
    selectInput("selected_y", "Variabel yang Dianalisis:", choices = kolom_tersedia)
  })

  # KPI Overview (Tab 1)
  output$kpi_overview <- renderUI({
    req(v$data, input$selected_y)
    total_rows <- format(nrow(v$data), big.mark = ",")
    years <- suppressWarnings(as.numeric(v$data$Tahun))
    range_str <- if (length(years) > 0 && !all(is.na(years))) {
      paste0(min(years, na.rm = TRUE), " – ", max(years, na.rm = TRUE))
    } else "-"

    avg_val <- if (input$selected_y %in% colnames(v$data)) {
      val <- mean(v$data[[input$selected_y]], na.rm = TRUE)
      if (is.na(val)) "-" else format(round(val, 1), big.mark = ",")
    } else "-"

    div(
      class = "kpi-grid",
      div(
        class = "kpi-tile",
        div(
          div(class = "kpi-label", "Total Periode"),
          div(class = "kpi-value", total_rows)
        ),
        div(class = "kpi-icon", icon("layer-group"))
      ),
      div(
        class = "kpi-tile",
        div(
          div(class = "kpi-label", "Rentang Tahun"),
          div(class = "kpi-value", range_str)
        ),
        div(class = "kpi-icon", icon("calendar"))
      ),
      div(
        class = "kpi-tile",
        div(
          div(class = "kpi-label", paste0("Rata-rata ", input$selected_y)),
          div(class = "kpi-value", avg_val)
        ),
        div(class = "kpi-icon", icon("chart-line"))
      )
    )
  })

  # Editor Data & Handler (dengan perbaikan indeks DT rownames = FALSE -> col + 1)
  output$table_clean <- renderDT({
    req(v$data)
    datatable(
      v$data,
      editable = "cell",
      selection = "single",
      rownames = FALSE,
      options = list(
        pageLength = 8,
        dom = "tp",
        scrollX = TRUE
      )
    )
  })

  observeEvent(input$table_clean_cell_edit, {
    req(v$data)
    info <- input$table_clean_cell_edit
    col_idx <- info$col + 1
    row_idx <- info$row

    if (row_idx >= 1 && row_idx <= nrow(v$data) && col_idx >= 1 && col_idx <= ncol(v$data)) {
      if (col_idx >= 3) {
        parsed <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(info$value))))
        if (is.na(parsed)) {
          showNotification("Nilai variabel harus berupa angka.", type = "warning")
        } else {
          v$data[row_idx, col_idx] <- parsed
        }
      } else {
        v$data[row_idx, col_idx] <- as.character(info$value)
      }
    }
  })

  observeEvent(input$btn_add, {
    req(v$data)
    df_curr <- v$data
    n <- nrow(df_curr)
    tahun_terakhir <- suppressWarnings(as.numeric(df_curr$Tahun[n]))
    if (is.na(tahun_terakhir)) tahun_terakhir <- 2025
    bulan_terakhir <- df_curr$Bulan[n]
    bulan_indo <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni",
                    "Juli", "Agustus", "September", "Oktober", "November", "Desember")
    idx <- match(bulan_terakhir, bulan_indo)

    if (is.na(idx)) {
      bulan_baru <- "Januari"
      tahun_baru <- tahun_terakhir + 1
    } else if (idx == 12) {
      bulan_baru <- "Januari"
      tahun_baru <- tahun_terakhir + 1
    } else {
      bulan_baru <- bulan_indo[idx + 1]
      tahun_baru <- tahun_terakhir
    }

    baris_baru <- df_curr[n, , drop = FALSE]
    baris_baru$Tahun <- as.character(tahun_baru)
    baris_baru$Bulan <- bulan_baru
    for (c in 3:ncol(baris_baru)) {
      baris_baru[1, c] <- round(mean(df_curr[, c], na.rm = TRUE), 0)
    }

    v$data <- rbind(df_curr, baris_baru)
  })

  observeEvent(input$btn_del, {
    req(v$data)
    sel <- input$table_clean_rows_selected
    if (length(sel) > 0 && nrow(v$data) > 6) {
      v$data <- v$data[-sel, , drop = FALSE]
    } else if (length(sel) > 0) {
      showNotification("Minimal harus tersisa 6 baris data untuk pemodelan.", type = "warning")
    }
  })

  observeEvent(input$reset_data, {
    req(v$raw_data)
    v$data <- v$raw_data
    showNotification("Data dikembalikan ke kondisi awal.", type = "message")
  })

  output$download_data <- downloadHandler(
    filename = function() paste0("data_foresight_", Sys.Date(), ".csv"),
    content = function(file) {
      req(v$data)
      write.csv(v$data, file, row.names = FALSE)
    }
  )

  # Shock Context & Handler
  output$shock_context <- renderUI({
    req(v$data, input$selected_y, input$shock_val)
    mean_val <- mean(v$data[[input$selected_y]], na.rm = TRUE)
    if (is.na(mean_val) || mean_val == 0) return(NULL)
    pct <- (input$shock_val / mean_val) * 100
    col <- if (pct < 0) "#DC2626" else "#059669"
    HTML(paste0(
      "<div style='font-size: 12.5px; color: ", col, "; font-weight: 600; margin: 4px 0 12px 0;'>",
      "Setara perubahan ", ifelse(pct >= 0, "+", ""), round(pct, 1), "% dari rata-rata historis.",
      "</div>"
    ))
  })

  observeEvent(input$btn_shock, {
    req(v$data, input$selected_y)
    df_shock <- v$data
    n <- nrow(df_shock)
    durasi <- min(max(1, input$shock_duration), n)
    start_idx <- n - durasi + 1
    df_shock[start_idx:n, input$selected_y] <- pmax(0, df_shock[start_idx:n, input$selected_y] + input$shock_val)
    v$data <- df_shock
    showNotification(paste("Simulasi diterapkan pada", durasi, "periode terakhir."), type = "warning")
  })

  observeEvent(input$btn_reset_shock, {
    req(v$original_backup)
    v$data <- v$original_backup
    showNotification("Data dikembalikan ke kondisi sebelum simulasi.", type = "message")
  })

  # ============================================================================
  # TIME SERIES OBJECT & SPLITTING
  # ============================================================================
  ts_full <- reactive({
    req(v$data, input$selected_y)
    req(input$selected_y %in% colnames(v$data))
    df <- v$data
    v_freq <- as.numeric(input$freq_choice)
    start_y <- suppressWarnings(as.numeric(df$Tahun[1]))
    if (is.na(start_y)) start_y <- 2022
    bulan_indo <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni",
                    "Juli", "Agustus", "September", "Oktober", "November", "Desember")
    start_m <- match(df$Bulan[1], bulan_indo)
    if (is.na(start_m)) start_m <- 1
    ts(df[[input$selected_y]], start = c(start_y, start_m), frequency = v_freq)
  })

  ts_clean_final <- reactive({
    req(ts_full())
    na.interp(ts_full())
  })

  ts_train <- reactive({
    req(ts_clean_final())
    total_len <- length(ts_clean_final())
    split_point <- max(3, min(total_len - 1, round(total_len * (input$train_ratio / 100))))
    res <- subset(ts_clean_final(), end = split_point)
    if (isTRUE(input$use_tsclean)) res <- forecast::tsclean(res)
    res
  })

  ts_test <- reactive({
    req(ts_clean_final())
    total_len <- length(ts_clean_final())
    split_point <- max(3, min(total_len - 1, round(total_len * (input$train_ratio / 100))))
    res <- subset(ts_clean_final(), start = split_point + 1)
    if (isTRUE(input$use_tsclean)) res <- forecast::tsclean(res)
    res
  })

  # Dekomposisi STL (Tab 1)
  output$decomp_plot <- renderPlot({
    req(ts_clean_final())
    validate(
      need(frequency(ts_clean_final()) > 1, "Dekomposisi musiman memerlukan frekuensi data > 1 (Bulanan atau Mingguan)."),
      need(length(ts_clean_final()) >= 2 * frequency(ts_clean_final()), "Data minimal sepanjang 2 siklus untuk memisahkan pola musiman.")
    )
    ts_obj <- ts_clean_final()
    decomp <- stl(ts_obj, s.window = "periodic")
    t_vals <- as.numeric(time(ts_obj))
    decomp_df <- rbind(
      data.frame(time = t_vals, value = as.numeric(ts_obj), komponen = "Aktual", stringsAsFactors = FALSE),
      data.frame(time = t_vals, value = as.numeric(decomp$time.series[, "seasonal"]), komponen = "Musiman", stringsAsFactors = FALSE),
      data.frame(time = t_vals, value = as.numeric(decomp$time.series[, "trend"]), komponen = "Tren", stringsAsFactors = FALSE),
      data.frame(time = t_vals, value = as.numeric(decomp$time.series[, "remainder"]), komponen = "Sisaan", stringsAsFactors = FALSE)
    )
    decomp_df$komponen <- factor(decomp_df$komponen, levels = c("Aktual", "Musiman", "Tren", "Sisaan"))
    warna_stl <- c("Aktual" = "#1E293B", "Musiman" = "#16A34A", "Tren" = "#2563EB", "Sisaan" = "#F59E0B")

    ggplot(decomp_df, aes(x = time, y = value, color = komponen)) +
      geom_line(linewidth = 0.85, show.legend = FALSE) +
      facet_grid(komponen ~ ., scales = "free_y", switch = "y") +
      scale_color_manual(values = warna_stl) +
      scale_y_continuous(labels = fmt_num_axis) +
      theme_foresight() +
      theme(
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, face = "bold", size = 9.5, color = "#0F172A", margin = margin(l = 6, r = 6)),
        panel.spacing = unit(6, "pt")
      ) +
      labs(
        title = paste("Dekomposisi Pola:", input$selected_y),
        subtitle = "Pemisahan komponen Aktual, Musiman, Tren Jangka Panjang, dan Sisaan",
        x = "Periode",
        y = NULL
      )
  }, res = 110)

  # ============================================================================
  # PEMODELAN (TRAIN/TEST & FULL)
  # ============================================================================
  h_test <- reactive({ req(ts_test()); max(1, length(ts_test())) })

  model_ses <- reactive({ req(ts_train()); ses(ts_train(), h = h_test()) })
  model_des <- reactive({ req(ts_train()); holt(ts_train(), h = h_test()) })
  model_tes <- reactive({
    req(ts_train())
    tryCatch(
      forecast(ets(ts_train(), model = "AAA"), h = h_test()),
      error = function(e) {
        tryCatch(
          forecast(ets(ts_train()), h = h_test()),
          error = function(err) forecast(ses(ts_train()), h = h_test())
        )
      }
    )
  })
  model_arima <- reactive({
    req(ts_train())
    if (isTRUE(input$custom_arima)) {
      tryCatch({
        fit <- Arima(ts_train(), order = c(input$arima_p, input$arima_d, input$arima_q))
        forecast(fit, h = h_test())
      }, error = function(e) {
        showNotification("Parameter ARIMA manual tidak cocok; beralih ke Auto ARIMA.", type = "warning")
        tryCatch(
          forecast(auto.arima(ts_train(), seasonal = TRUE), h = h_test()),
          error = function(err) forecast(auto.arima(ts_train(), seasonal = FALSE), h = h_test())
        )
      })
    } else {
      tryCatch(
        forecast(auto.arima(ts_train(), seasonal = TRUE), h = h_test()),
        error = function(e) forecast(auto.arima(ts_train(), seasonal = FALSE), h = h_test())
      )
    }
  })

  # Matriks Akurasi (Single Source of Truth)
  accuracy_summary <- reactive({
    req(model_ses(), model_des(), model_tes(), model_arima(), ts_test(), input$selected_methods)
    min_len <- min(length(ts_test()), length(model_ses()$mean))
    ts_test_trimmed <- subset(ts_test(), end = min_len)
    df_list <- list()

    if ("SES" %in% input$selected_methods) {
      pred <- subset(model_ses()$mean, end = min_len)
      acc <- accuracy(pred, ts_test_trimmed)[1, c("RMSE", "MAPE")]
      df_list[[length(df_list) + 1]] <- data.frame(Kode = "SES", Metode = "SES (Rata-rata Halus)", RMSE = acc["RMSE"], MAPE = acc["MAPE"], stringsAsFactors = FALSE)
    }
    if ("DES" %in% input$selected_methods) {
      pred <- subset(model_des()$mean, end = min_len)
      acc <- accuracy(pred, ts_test_trimmed)[1, c("RMSE", "MAPE")]
      df_list[[length(df_list) + 1]] <- data.frame(Kode = "DES", Metode = "DES (Holt's Linear)", RMSE = acc["RMSE"], MAPE = acc["MAPE"], stringsAsFactors = FALSE)
    }
    if ("TES" %in% input$selected_methods) {
      pred <- subset(model_tes()$mean, end = min_len)
      acc <- accuracy(pred, ts_test_trimmed)[1, c("RMSE", "MAPE")]
      df_list[[length(df_list) + 1]] <- data.frame(Kode = "TES", Metode = "TES (Holt-Winters)", RMSE = acc["RMSE"], MAPE = acc["MAPE"], stringsAsFactors = FALSE)
    }
    if ("ARIMA" %in% input$selected_methods) {
      pred <- subset(model_arima()$mean, end = min_len)
      acc <- accuracy(pred, ts_test_trimmed)[1, c("RMSE", "MAPE")]
      df_list[[length(df_list) + 1]] <- data.frame(Kode = "ARIMA", Metode = "ARIMA / SARIMA", RMSE = acc["RMSE"], MAPE = acc["MAPE"], stringsAsFactors = FALSE)
    }

    if (length(df_list) == 0) {
      return(data.frame(Kode = character(), Metode = character(), RMSE = numeric(), MAPE = numeric(), stringsAsFactors = FALSE))
    }
    do.call(rbind, df_list)
  })

  # Banner Rekomendasi Utama (Bahasa Awam)
  output$kesimpulan_global <- renderUI({
    req(accuracy_summary(), input$selected_y)
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    if (nrow(df_valid) == 0) {
      return(div(class = "status-card warn", "Pilih minimal satu metode di Pengaturan Lanjutan pada sidebar."))
    }

    idx_mape <- which.min(df_valid$MAPE)
    best_name <- df_valid$Metode[idx_mape]
    best_mape <- round(df_valid$MAPE[idx_mape], 2)
    approx_acc <- round(max(0, 100 - best_mape), 1)

    idx_rmse <- which.min(df_valid$RMSE)
    best_rmse_name <- df_valid$Metode[idx_rmse]

    extra_note <- if (best_name == best_rmse_name) {
      "Metode ini juga mencatat selisih nilai absolut (RMSE) paling rendah."
    } else {
      paste0("Catatan: untuk meredam selisih angka ekstrem (RMSE), ", best_rmse_name, " sedikit lebih unggul.")
    }

    div(
      class = "rec-banner",
      div(class = "rec-banner-icon", icon("award")),
      div(
        div(class = "rec-banner-title", paste0("Rekomendasi Terbaik untuk ", input$selected_y, ": ", best_name)),
        p(class = "rec-banner-text",
          HTML(paste0(
            "Model ini memiliki rata-rata meleset paling kecil, yaitu <b>", best_mape, "%</b> (tingkat akurasi sekitar <b>", approx_acc, "%</b>). ",
            extra_note
          ))
        )
      )
    )
  })

  # Kartu Skor Model
  output$kpi_cards <- renderUI({
    req(accuracy_summary())
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)

    best_idx <- which.min(df_valid$MAPE)
    cards <- lapply(seq_len(nrow(df_valid)), function(i) {
      is_best <- (i == best_idx)
      div(
        class = paste("score-card", if (is_best) "is-best" else ""),
        if (is_best) div(class = "score-badge", icon("check", style = "margin-right: 4px;"), "Rekomendasi"),
        div(class = "score-name", df_valid$Metode[i]),
        div(class = "score-val", paste0(round(df_valid$MAPE[i], 2), "%")),
        div(class = "score-sub", paste0("Error rata-rata (MAPE) • RMSE: ", format(round(df_valid$RMSE[i], 1), big.mark = ",")))
      )
    })

    div(class = "score-grid", cards)
  })

  # Grafik Validasi Interaktif
  output$comparison_plot <- renderPlotly({
    req(ts_train(), ts_test(), input$selected_methods, input$selected_y)
    train_ts <- ts_train()
    test_ts <- ts_test()
    last_train_t <- tail(as.numeric(time(train_ts)), 1)

    train_df <- data.frame(
      time = as.numeric(time(train_ts)),
      value = as.numeric(train_ts),
      series = "Data Latih",
      stringsAsFactors = FALSE
    )
    dfs <- list(
      train_df,
      bridge_series_df(train_ts, test_ts, "Data Uji (Aktual)")
    )
    warna <- c("Data Latih" = "#1E293B", "Data Uji (Aktual)" = "#F59E0B")

    if ("SES" %in% input$selected_methods) {
      dfs[[length(dfs) + 1]] <- bridge_series_df(train_ts, model_ses()$mean, "SES")
      warna <- c(warna, "SES" = "#F43F5E")
    }
    if ("DES" %in% input$selected_methods) {
      dfs[[length(dfs) + 1]] <- bridge_series_df(train_ts, model_des()$mean, "DES")
      warna <- c(warna, "DES" = "#2563EB")
    }
    if ("TES" %in% input$selected_methods) {
      dfs[[length(dfs) + 1]] <- bridge_series_df(train_ts, model_tes()$mean, "TES")
      warna <- c(warna, "TES" = "#16A34A")
    }
    if ("ARIMA" %in% input$selected_methods) {
      dfs[[length(dfs) + 1]] <- bridge_series_df(train_ts, model_arima()$mean, "ARIMA")
      warna <- c(warna, "ARIMA" = "#9333EA")
    }

    plot_df <- do.call(rbind, dfs)
    plot_df$series <- factor(plot_df$series, levels = names(warna))

    p_gg <- ggplot(plot_df, aes(x = time, y = value, color = series, group = series)) +
      geom_vline(xintercept = last_train_t, linetype = "dashed", color = "#94A3B8", linewidth = 0.7) +
      geom_line(linewidth = 0.95) +
      scale_color_manual(values = warna) +
      scale_y_continuous(labels = fmt_num_axis) +
      theme_foresight() +
      labs(
        title = paste("Validasi Model:", input$selected_y),
        x = "Periode",
        y = input$selected_y,
        color = ""
      )

    apply_plotly_theme(p_gg, unified_hover = TRUE, show_legend = TRUE)
  })

  # Detail Statistik (dalam Panel Lipat)
  output$accuracy_table <- renderTable({
    req(accuracy_summary())
    df <- accuracy_summary()
    if (nrow(df) == 0) return(NULL)
    df[, c("Metode", "RMSE", "MAPE")]
  }, digits = 2, striped = TRUE, hover = TRUE)

  output$accuracy_bar_plot <- renderPlotly({
    req(accuracy_summary())
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)

    p <- ggplot(df_valid, aes(x = reorder(Metode, -MAPE), y = MAPE, fill = Metode)) +
      geom_col(width = 0.55, color = "#1E293B", linewidth = 0.6, show.legend = FALSE) +
      geom_text(aes(label = paste0(round(MAPE, 2), "%")),
                hjust = -0.15, size = 3.5, fontface = "bold", color = "#0F172A") +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.24))) +
      theme_foresight() +
      labs(x = NULL, y = "MAPE (%)", title = "Perbandingan Error MAPE (%)") +
      scale_fill_manual(values = c(
        "SES (Rata-rata Halus)" = "#F43F5E",
        "DES (Holt's Linear)" = "#2563EB",
        "TES (Holt-Winters)" = "#16A34A",
        "ARIMA / SARIMA" = "#9333EA"
      ))

    p_pl <- apply_plotly_theme(p, unified_hover = FALSE, show_legend = FALSE, auto_margin_y = TRUE)
    max_mape <- max(df_valid$MAPE, na.rm = TRUE)
    for (idx in seq_along(p_pl$x$data)) {
      if (identical(p_pl$x$data[[idx]]$mode, "text")) {
        p_pl$x$data[[idx]]$textposition <- "middle right"
        p_pl$x$data[[idx]]$x <- as.numeric(p_pl$x$data[[idx]]$x) + max_mape * 0.015
      }
    }
    p_pl
  })

  output$kesimpulan_individual <- renderUI({
    req(accuracy_summary())
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)

    best_idx <- which.min(df_valid$MAPE)
    desc_map <- list(
      "SES" = "Cocok untuk data yang relatif datar tanpa tren naik/turun maupun pola musiman.",
      "DES" = "Menangkap arah tren naik atau turun jangka panjang, tanpa pola musiman.",
      "TES" = "Ideal untuk data yang memiliki tren sekaligus pola berulang tiap siklus (musiman).",
      "ARIMA" = "Membaca pola autokorelasi historis secara statistik untuk data kompleks."
    )

    items <- lapply(seq_len(nrow(df_valid)), function(i) {
      kode <- df_valid$Kode[i]
      is_best <- (i == best_idx)
      badge <- if (is_best) {
        "<span style='background:#FACC15;color:#0F172A;border:1.5px solid #1E293B;padding:2px 9px;border-radius:999px;font-size:11px;font-weight:800;'>Terbaik</span>"
      } else {
        "<span style='background:#F1F5F9;color:#1E293B;border:1.5px solid #1E293B;padding:2px 9px;border-radius:999px;font-size:11px;font-weight:700;'>Alternatif</span>"
      }
      paste0(
        "<div style='padding:11px 13px;border:2px solid #1E293B;border-radius:12px;margin-bottom:10px;background:#FFFFFF;box-shadow:2px 2px 0 #1E293B;'>",
        "<div style='display:flex;justify-content:space-between;align-items:center;'>",
        "<span><b>", df_valid$Metode[i], "</b> &middot; MAPE ", round(df_valid$MAPE[i], 2), "%</span>",
        badge,
        "</div>",
        "<div style='font-size:12.5px;color:#334155;margin-top:4px;'>", desc_map[[kode]], "</div>",
        "</div>"
      )
    })

    HTML(paste(items, collapse = ""))
  })

  output$model_info_table <- renderTable({
    req(model_ses(), model_des(), model_tes(), model_arima(), input$selected_methods)
    df_list <- list()

    if ("SES" %in% input$selected_methods && !is.null(model_ses()$model)) {
      m <- model_ses()$model
      df_list[[length(df_list) + 1]] <- data.frame(
        Metode = "SES", Struktur = paste0("ETS(", m$components[1], ",", m$components[2], ",", m$components[3], ")"),
        AIC = m$aic, BIC = m$bic, LogLik = m$loglik
      )
    }
    if ("DES" %in% input$selected_methods && !is.null(model_des()$model)) {
      m <- model_des()$model
      df_list[[length(df_list) + 1]] <- data.frame(
        Metode = "DES", Struktur = paste0("ETS(", m$components[1], ",", m$components[2], ",", m$components[3], ")"),
        AIC = m$aic, BIC = m$bic, LogLik = m$loglik
      )
    }
    if ("TES" %in% input$selected_methods && !is.null(model_tes()$model)) {
      m <- model_tes()$model
      df_list[[length(df_list) + 1]] <- data.frame(
        Metode = "TES", Struktur = paste0("ETS(", m$components[1], ",", m$components[2], ",", m$components[3], ")"),
        AIC = m$aic, BIC = m$bic, LogLik = m$loglik
      )
    }
    if ("ARIMA" %in% input$selected_methods && !is.null(model_arima()$model)) {
      m <- model_arima()$model
      struct_str <- trimws(gsub("Series: .*", "", capture.output(print(m))[1]))
      if (is.null(struct_str) || struct_str == "") struct_str <- "ARIMA"
      df_list[[length(df_list) + 1]] <- data.frame(
        Metode = "ARIMA / SARIMA", Struktur = struct_str,
        AIC = m$aic, BIC = m$bic, LogLik = m$loglik
      )
    }

    if (length(df_list) == 0) return(NULL)
    do.call(rbind, df_list)
  }, digits = 2, striped = TRUE, hover = TRUE)

  output$download_forecast <- downloadHandler(
    filename = function() paste0("hasil_validasi_", Sys.Date(), ".csv"),
    content = function(file) {
      req(v$data, input$selected_y, input$selected_methods)
      df_data <- v$data
      split_point <- max(3, min(nrow(df_data) - 1, round(nrow(df_data) * (input$train_ratio / 100))))
      test_rows <- df_data[(split_point + 1):nrow(df_data), , drop = FALSE]
      export_df <- data.frame(
        Tahun = test_rows$Tahun,
        Bulan = test_rows$Bulan,
        Aktual = test_rows[[input$selected_y]],
        stringsAsFactors = FALSE
      )
      min_len <- nrow(export_df)
      if ("SES" %in% input$selected_methods) export_df$SES <- as.numeric(model_ses()$mean)[1:min_len]
      if ("DES" %in% input$selected_methods) export_df$DES <- as.numeric(model_des()$mean)[1:min_len]
      if ("TES" %in% input$selected_methods) export_df$TES <- as.numeric(model_tes()$mean)[1:min_len]
      if ("ARIMA" %in% input$selected_methods) export_df$ARIMA <- as.numeric(model_arima()$mean)[1:min_len]
      write.csv(export_df, file, row.names = FALSE)
    }
  )

  # ============================================================================
  # TAB 3: PROYEKSI MASA DEPAN & GOAL SEEKING
  # ============================================================================
  model_ses_full <- reactive({ req(ts_clean_final()); ses(ts_clean_final(), h = input$fh) })
  model_des_full <- reactive({ req(ts_clean_final()); holt(ts_clean_final(), h = input$fh) })
  model_tes_full <- reactive({
    req(ts_clean_final())
    tryCatch(
      forecast(ets(ts_clean_final(), model = "AAA"), h = input$fh),
      error = function(e) {
        tryCatch(
          forecast(ets(ts_clean_final()), h = input$fh),
          error = function(err) forecast(ses(ts_clean_final()), h = input$fh)
        )
      }
    )
  })
  model_arima_full <- reactive({
    req(ts_clean_final())
    if (isTRUE(input$custom_arima)) {
      tryCatch({
        fit <- Arima(ts_clean_final(), order = c(input$arima_p, input$arima_d, input$arima_q))
        forecast(fit, h = input$fh)
      }, error = function(e) {
        tryCatch(
          forecast(auto.arima(ts_clean_final(), seasonal = TRUE), h = input$fh),
          error = function(err) forecast(auto.arima(ts_clean_final(), seasonal = FALSE), h = input$fh)
        )
      })
    } else {
      tryCatch(
        forecast(auto.arima(ts_clean_final(), seasonal = TRUE), h = input$fh),
        error = function(e) forecast(auto.arima(ts_clean_final(), seasonal = FALSE), h = input$fh)
      )
    }
  })

  best_model_type <- reactive({
    req(accuracy_summary())
    df <- accuracy_summary()
    df_valid <- df[!is.na(df$MAPE), ]
    if (nrow(df_valid) == 0) return(NULL)
    df_valid$Kode[which.min(df_valid$MAPE)]
  })

  add_forecast_ribbon <- function(p_obj, fc_obj, base_ts = NULL) {
    tryCatch({
      times <- as.numeric(time(fc_obj$mean))
      lower_80 <- as.numeric(fc_obj$lower[, 1])
      upper_80 <- as.numeric(fc_obj$upper[, 1])
      lower_95 <- as.numeric(fc_obj$lower[, 2])
      upper_95 <- as.numeric(fc_obj$upper[, 2])

      if (!is.null(base_ts)) {
        t_base <- as.numeric(time(base_ts))
        y_base <- as.numeric(base_ts)
        valid_base <- which(!is.na(y_base))
        if (length(valid_base) > 0) {
          last_idx <- tail(valid_base, 1)
          times <- c(t_base[last_idx], times)
          lower_80 <- c(y_base[last_idx], lower_80)
          upper_80 <- c(y_base[last_idx], upper_80)
          lower_95 <- c(y_base[last_idx], lower_95)
          upper_95 <- c(y_base[last_idx], upper_95)
        }
      }

      ribbon_df <- data.frame(
        time = times,
        lower_80 = lower_80,
        upper_80 = upper_80,
        lower_95 = lower_95,
        upper_95 = upper_95
      )
      p_obj +
        geom_ribbon(data = ribbon_df, aes(x = time, ymin = lower_95, ymax = upper_95),
                    fill = "#38BDF8", alpha = 0.16, inherit.aes = FALSE, show.legend = FALSE) +
        geom_ribbon(data = ribbon_df, aes(x = time, ymin = lower_80, ymax = upper_80),
                    fill = "#2563EB", alpha = 0.22, inherit.aes = FALSE, show.legend = FALSE)
    }, error = function(e) p_obj)
  }

  output$future_plot <- renderPlotly({
    req(ts_clean_final(), input$selected_methods, input$selected_y)
    hist_ts <- ts_clean_final()
    last_hist_t <- tail(as.numeric(time(hist_ts)), 1)
    best_type <- tryCatch(best_model_type(), error = function(e) NULL)

    p <- ggplot()
    hist_df <- data.frame(
      time = as.numeric(time(hist_ts)),
      value = as.numeric(hist_ts),
      series = "Historis",
      stringsAsFactors = FALSE
    )
    dfs <- list(hist_df)
    warna <- c("Historis" = "#1E293B")

    if ("SES" %in% input$selected_methods) {
      fc_ses <- model_ses_full()
      dfs[[length(dfs) + 1]] <- bridge_series_df(hist_ts, fc_ses$mean, "Proyeksi SES")
      warna <- c(warna, "Proyeksi SES" = "#F43F5E")
      if (identical(best_type, "SES")) p <- add_forecast_ribbon(p, fc_ses, hist_ts)
    }
    if ("DES" %in% input$selected_methods) {
      fc_des <- model_des_full()
      dfs[[length(dfs) + 1]] <- bridge_series_df(hist_ts, fc_des$mean, "Proyeksi DES")
      warna <- c(warna, "Proyeksi DES" = "#2563EB")
      if (identical(best_type, "DES")) p <- add_forecast_ribbon(p, fc_des, hist_ts)
    }
    if ("TES" %in% input$selected_methods) {
      fc_tes <- model_tes_full()
      dfs[[length(dfs) + 1]] <- bridge_series_df(hist_ts, fc_tes$mean, "Proyeksi TES")
      warna <- c(warna, "Proyeksi TES" = "#16A34A")
      if (identical(best_type, "TES")) p <- add_forecast_ribbon(p, fc_tes, hist_ts)
    }
    if ("ARIMA" %in% input$selected_methods) {
      fc_ari <- model_arima_full()
      dfs[[length(dfs) + 1]] <- bridge_series_df(hist_ts, fc_ari$mean, "Proyeksi ARIMA")
      warna <- c(warna, "Proyeksi ARIMA" = "#9333EA")
      if (identical(best_type, "ARIMA")) p <- add_forecast_ribbon(p, fc_ari, hist_ts)
    }

    plot_df <- do.call(rbind, dfs)
    plot_df$series <- factor(plot_df$series, levels = names(warna))

    p <- p +
      geom_vline(xintercept = last_hist_t, linetype = "dashed", color = "#94A3B8", linewidth = 0.7) +
      geom_line(data = plot_df, aes(x = time, y = value, color = series, group = series), linewidth = 0.95)

    p <- tryCatch({
      if (isTRUE(input$show_target_path) && !is.null(input$target_value) && !is.null(input$target_step)) {
        y_vals <- v$data[[input$selected_y]]
        last_val <- y_vals[length(y_vals)]
        fc_obj <- if ("TES" %in% input$selected_methods) model_tes_full() else
          if ("ARIMA" %in% input$selected_methods) model_arima_full() else
            if ("DES" %in% input$selected_methods) model_des_full() else model_ses_full()

        times_fc <- time(fc_obj$mean)
        times_hist <- time(hist_ts)
        target_df <- data.frame(
          time = c(times_hist[length(times_hist)], times_fc[min(length(times_fc), input$target_step)]),
          value = c(last_val, input$target_value)
        )
        p <- p +
          geom_line(data = target_df, aes(x = time, y = value), color = "#EA580C", linetype = "dashed", linewidth = 1, inherit.aes = FALSE) +
          geom_point(data = target_df[2, , drop = FALSE], aes(x = time, y = value), color = "#C2410C", size = 3.5, inherit.aes = FALSE)
      }
      p
    }, error = function(e) p)

    p_gg <- p +
      scale_color_manual(values = warna) +
      scale_y_continuous(labels = fmt_num_axis) +
      theme_foresight() +
      labs(title = paste("Proyeksi Masa Depan:", input$selected_y), x = "Periode", y = input$selected_y, color = "")

    apply_plotly_theme(p_gg, unified_hover = TRUE, show_legend = TRUE)
  })

  future_data_df <- reactive({
    req(input$selected_methods, input$selected_y, input$fh)
    fc_obj <- if ("SES" %in% input$selected_methods) model_ses_full() else
      if ("DES" %in% input$selected_methods) model_des_full() else
        if ("TES" %in% input$selected_methods) model_tes_full() else
          if ("ARIMA" %in% input$selected_methods) model_arima_full() else NULL
    req(fc_obj)

    times <- time(fc_obj$mean)
    v_freq <- as.numeric(input$freq_choice)
    years <- floor(times)
    months_indo <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni",
                     "Juli", "Agustus", "September", "Oktober", "November", "Desember")

    month_names <- if (v_freq == 12) {
      m_indices <- pmin(12, pmax(1, round((times - years) * 12) + 1))
      months_indo[m_indices]
    } else if (v_freq == 52) {
      paste0("Minggu-", round((times - years) * 52) + 1)
    } else "-"

    df <- data.frame(Tahun = as.character(years), Periode = month_names, stringsAsFactors = FALSE)
    if ("SES" %in% input$selected_methods) df$SES <- round(as.numeric(model_ses_full()$mean), 1)
    if ("DES" %in% input$selected_methods) df$DES <- round(as.numeric(model_des_full()$mean), 1)
    if ("TES" %in% input$selected_methods) df$TES <- round(as.numeric(model_tes_full()$mean), 1)
    if ("ARIMA" %in% input$selected_methods) df$ARIMA <- round(as.numeric(model_arima_full()$mean), 1)

    best_type <- tryCatch(best_model_type(), error = function(e) NULL)
    if (!is.null(best_type)) {
      best_fc <- switch(best_type,
                        "SES" = model_ses_full(),
                        "DES" = model_des_full(),
                        "TES" = model_tes_full(),
                        "ARIMA" = model_arima_full(),
                        NULL)
      if (!is.null(best_fc)) {
        df[[paste0("Batas_Bawah_80_(", best_type, ")")]] <- round(as.numeric(best_fc$lower[, 1]), 1)
        df[[paste0("Batas_Atas_80_(", best_type, ")")]] <- round(as.numeric(best_fc$upper[, 1]), 1)
      }
    }
    df
  })

  output$future_table <- renderDT({
    req(future_data_df())
    datatable(future_data_df(), rownames = FALSE, options = list(pageLength = 12, dom = "tp", scrollX = TRUE))
  })

  output$download_future_csv <- downloadHandler(
    filename = function() paste0("proyeksi_masa_depan_", Sys.Date(), ".csv"),
    content = function(file) {
      req(future_data_df())
      write.csv(future_data_df(), file, row.names = FALSE)
    }
  )

  # Goal Seeking
  output$goal_seeking_inputs <- renderUI({
    req(v$data, input$selected_y, input$fh)
    y_vals <- v$data[[input$selected_y]]
    last_val <- y_vals[length(y_vals)]
    tagList(
      numericInput("target_value", "Target Nilai yang Ingin Dicapai:", value = round(last_val * 1.15, 0)),
      sliderInput("target_step", "Dicapai pada Periode Ke-:", min = 1, max = input$fh, value = input$fh, step = 1),
      checkboxInput("show_target_path", "Tampilkan garis target di grafik", value = TRUE)
    )
  })

  output$goal_seeking_results <- renderUI({
    req(v$data, input$selected_y, input$target_value, input$target_step, input$freq_choice)
    y_vals <- v$data[[input$selected_y]]
    n_hist <- length(y_vals)
    last_val <- y_vals[n_hist]
    target_val <- input$target_value
    h <- input$target_step

    if (is.null(last_val) || is.na(last_val) || last_val <= 0 || is.na(target_val) || target_val <= 0) {
      return(div(class = "status-card warn", "Masukkan nilai target lebih besar dari 0."))
    }

    req_growth <- (target_val / last_val)^(1 / h) - 1
    hist_pct <- diff(y_vals) / y_vals[-n_hist]
    hist_pct <- hist_pct[is.finite(hist_pct)]
    avg_hist <- mean(hist_pct, na.rm = TRUE)
    vol <- sd(hist_pct, na.rm = TRUE)
    if (is.na(vol) || vol == 0) vol <- 0.05
    if (is.na(avg_hist)) avg_hist <- 0

    diff_avg <- abs(req_growth - avg_hist)
    if (diff_avg <= vol) {
      card_cls <- "ok"
      status_lbl <- "Realistis (Sesuai Tren Historis)"
      desc_lbl <- "Pertumbuhan yang dibutuhkan masih berada dalam rentang fluktuasi normal data historis."
    } else if (diff_avg <= 2.5 * vol) {
      card_cls <- "warn"
      status_lbl <- "Cukup Menantang"
      desc_lbl <- "Membutuhkan dorongan pertumbuhan di atas rata-rata historis, namun masih dalam jangkauan wajar."
    } else {
      card_cls <- "bad"
      status_lbl <- "Sangat Ambisius"
      desc_lbl <- "Membutuhkan laju pertumbuhan jauh di atas pola historis; perlu strategi atau perubahan besar."
    }

    best_type <- tryCatch(best_model_type(), error = function(e) NULL)
    fc_val <- NA
    if (!is.null(best_type)) {
      best_fc <- switch(best_type,
                        "SES" = if ("SES" %in% input$selected_methods) model_ses_full() else NULL,
                        "DES" = if ("DES" %in% input$selected_methods) model_des_full() else NULL,
                        "TES" = if ("TES" %in% input$selected_methods) model_tes_full() else NULL,
                        "ARIMA" = if ("ARIMA" %in% input$selected_methods) model_arima_full() else NULL,
                        NULL)
      if (!is.null(best_fc)) fc_val <- as.numeric(best_fc$mean)[h]
    }

    v_freq <- as.numeric(input$freq_choice)
    freq_lbl <- if (v_freq == 12) "bulan" else if (v_freq == 52) "minggu" else "tahun"

    comp_html <- if (!is.na(fc_val)) {
      gap <- target_val - fc_val
      if (gap > 0) {
        paste0("Proyeksi model terbaik memperkirakan <b>", format(round(fc_val, 0), big.mark = ","),
               "</b>, sehingga masih ada selisih <b>", format(round(gap, 0), big.mark = ","), "</b> di bawah target.")
      } else {
        paste0("Proyeksi model terbaik memperkirakan <b>", format(round(fc_val, 0), big.mark = ","),
               "</b>, sudah melampaui target sebesar <b>", format(round(abs(gap), 0), big.mark = ","), "</b>.")
      }
    } else ""

    div(
      class = paste("status-card", card_cls),
      style = "margin-top: 0;",
      div(style = "font-size: 15px; font-weight: 700; margin-bottom: 6px;", status_lbl),
      p(style = "margin: 0 0 8px 0; font-size: 13.5px;", desc_lbl),
      div(
        style = "font-size: 13px; line-height: 1.6;",
        HTML(paste0(
          "Pertumbuhan dibutuhkan: <b>", round(req_growth * 100, 2), "% per ", freq_lbl, "</b> ",
          "(rata-rata historis: ", round(avg_hist * 100, 2), "%).<br>",
          comp_html
        ))
      )
    )
  })

  # ============================================================================
  # TAB 4: UJI KELAYAKAN (LANJUTAN)
  # ============================================================================
  output$feasibility_overview <- renderUI({
    req(ts_clean_final(), input$diag_model_choice)
    adf_res <- tryCatch(tseries::adf.test(ts_clean_final()), error = function(e) NULL)
    res_vec <- switch(input$diag_model_choice,
                      "SES" = model_ses()$residuals,
                      "DES" = model_des()$residuals,
                      "TES" = model_tes()$residuals,
                      "ARIMA" = model_arima()$residuals)
    res_vec <- na.omit(res_vec)
    v_freq <- as.numeric(input$freq_choice)
    lag_val <- min(ifelse(v_freq > 1, 2 * v_freq, 10), max(1, length(res_vec) - 1))
    lb_res <- if (length(res_vec) >= 5) tryCatch(Box.test(res_vec, lag = lag_val, type = "Ljung-Box"), error = function(e) NULL) else NULL

    adf_ok <- !is.null(adf_res) && adf_res$p.value < 0.05
    lb_ok <- !is.null(lb_res) && lb_res$p.value >= 0.05

    if (lb_ok) {
      div(
        class = "rec-banner",
        div(class = "rec-banner-icon", icon("circle-check")),
        div(
          div(class = "rec-banner-title", paste0("Model ", input$diag_model_choice, " Layak Digunakan")),
          p(class = "rec-banner-text",
            paste0("Sisaan model sudah bersifat acak (Ljung-Box p = ", round(lb_res$p.value, 3), "), menandakan pola utama data sudah berhasil ditangkap. ",
                   if (!adf_ok) "Data asli memiliki tren/musiman sehingga tidak stasioner pada d=0, dan itu wajar." else "Data asli juga sudah stasioner."))
        )
      )
    } else {
      div(
        class = "status-card warn",
        style = "margin-top: 0; margin-bottom: 18px;",
        div(style = "font-weight: 700; font-size: 14.5px; margin-bottom: 4px;", paste0("Model ", input$diag_model_choice, " Masih Menyisakan Pola")),
        p(style = "margin: 0; font-size: 13px;",
          "Uji Ljung-Box mendeteksi sisaan belum sepenuhnya acak. Coba pilih model lain (misalnya TES atau ARIMA) pada dropdown di bawah untuk hasil yang lebih bersih.")
      )
    }
  })

  output$preview_diff_plot <- renderPlot({
    req(ts_clean_final())
    d <- as.numeric(input$plot_diff_choice)
    p_data <- if (d == 0) ts_clean_final() else diff(ts_clean_final(), differences = d)
    df_diff <- data.frame(
      time = as.numeric(time(p_data)),
      value = as.numeric(p_data),
      stringsAsFactors = FALSE
    )
    df_diff <- df_diff[!is.na(df_diff$value), , drop = FALSE]

    p <- ggplot(df_diff, aes(x = time, y = value))
    if (d == 0) {
      p <- p +
        geom_area(fill = "#38BDF8", alpha = 0.16) +
        geom_line(color = "#2563EB", linewidth = 1.0)
    } else {
      p <- p +
        geom_hline(yintercept = 0, linetype = "dashed", color = "#EF4444", linewidth = 0.7) +
        geom_line(color = "#2563EB", linewidth = 0.95)
    }
    if (nrow(df_diff) <= 60 && nrow(df_diff) > 0) {
      p <- p + geom_point(fill = "#FACC15", color = "#1E293B", shape = 21, size = 2.3, stroke = 0.7)
    }

    p +
      scale_y_continuous(labels = fmt_num_axis) +
      theme_foresight() +
      labs(
        title = paste0("Grafik Stasioneritas: ", input$selected_y, " (d = ", d, ")"),
        subtitle = if (d == 0) "Data Aktual Setelah Interpolasi" else paste("Hasil Differencing Orde ke-", d),
        x = "Periode",
        y = input$selected_y
      )
  }, res = 110)

  output$adf_preview_test <- renderUI({
    req(ts_clean_final())
    d <- as.numeric(input$plot_diff_choice)
    p_data <- if (d == 0) ts_clean_final() else diff(ts_clean_final(), differences = d)
    test_res <- tryCatch(tseries::adf.test(p_data), error = function(e) NULL)
    if (is.null(test_res)) {
      return(div(class = "status-card warn", "Uji ADF tidak dapat dijalankan karena panjang data tidak mencukupi."))
    }
    pval <- test_res$p.value
    is_ok <- pval < 0.05
    div(
      class = paste("status-card", if (is_ok) "ok" else "warn"),
      div(style = "font-weight: 700; margin-bottom: 4px;",
          if (is_ok) "Data Sudah Stabil (Stasioner)" else "Data Belum Stabil (Non-Stasioner)"),
      div(style = "font-size: 13px;",
          paste0("Statistik Dickey-Fuller: ", round(test_res$statistic, 3), " | p-value: ", round(pval, 4),
                 if (is_ok) " (< 0.05)" else " (>= 0.05; wajar jika data masih memiliki tren/musiman)."))
    )
  })

  output$acf_plot <- renderPlot({
    req(input$diag_model_choice)
    res <- switch(input$diag_model_choice,
                  "SES" = model_ses()$residuals,
                  "DES" = model_des()$residuals,
                  "TES" = model_tes()$residuals,
                  "ARIMA" = model_arima()$residuals)
    req(res)
    ggAcf(res) +
      theme_foresight() +
      labs(
        title = paste("ACF Sisaan -", input$diag_model_choice),
        subtitle = "Batang di dalam batas biru = sisaan acak",
        x = "Lag",
        y = "Autokorelasi"
      )
  }, res = 110)

  output$pacf_plot <- renderPlot({
    req(input$diag_model_choice)
    res <- switch(input$diag_model_choice,
                  "SES" = model_ses()$residuals,
                  "DES" = model_des()$residuals,
                  "TES" = model_tes()$residuals,
                  "ARIMA" = model_arima()$residuals)
    req(res)
    ggPacf(res) +
      theme_foresight() +
      labs(
        title = paste("PACF Sisaan -", input$diag_model_choice),
        subtitle = "Cek korelasi parsial antar jeda waktu",
        x = "Lag",
        y = "Autokorelasi Parsial"
      )
  }, res = 110)

  output$ljung_box_result <- renderUI({
    req(input$diag_model_choice)
    res <- switch(input$diag_model_choice,
                  "SES" = model_ses()$residuals,
                  "DES" = model_des()$residuals,
                  "TES" = model_tes()$residuals,
                  "ARIMA" = model_arima()$residuals)
    res <- na.omit(res)
    if (length(res) < 5) {
      return(div(class = "status-card warn", "Data sisaan terlalu sedikit untuk uji Ljung-Box."))
    }
    v_freq <- as.numeric(input$freq_choice)
    lag_val <- min(ifelse(v_freq > 1, 2 * v_freq, 10), length(res) - 1)
    test_res <- tryCatch(Box.test(res, lag = lag_val, type = "Ljung-Box"), error = function(e) NULL)
    if (is.null(test_res)) return(NULL)

    pval <- test_res$p.value
    is_ok <- pval >= 0.05
    div(
      class = paste("status-card", if (is_ok) "ok" else "bad"),
      div(style = "font-weight: 700; margin-bottom: 4px;",
          if (is_ok) "Sisaan Bersifat Acak (White Noise)" else "Sisaan Masih Mengandung Pola Autokorelasi"),
      div(style = "font-size: 13px;",
          paste0("Ljung-Box (Lag = ", lag_val, "): Chi-Square = ", round(test_res$statistic, 3),
                 " | p-value = ", round(pval, 4),
                 if (is_ok) " (>= 0.05, model layak)." else " (< 0.05, pertimbangkan model lain)."))
    )
  })
}

# ==============================================================================
# 3. EKSEKUSI APLIKASI
# ==============================================================================
shinyApp(ui, server)
