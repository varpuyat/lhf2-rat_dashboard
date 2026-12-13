# =============================================================================
# rat_page.R — the item chart and the printable one-page summary (A4)
# =============================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(htmltools)
})

# Rating colours: diverging orange (low) -> blue/green (high), grey for DK.
# Checked with the dataviz palette validator (lightness, chroma, CVD
# separation pass). Light segments fall below 3:1 contrast, so every segment
# with 2+ answers carries its count as a label, and the Item details tab
# gives the same numbers as a table.
rating_cols <- c(`0` = "#9c3d0c", `1` = "#e08a52", `2` = "#3aa89b", `3` = "#0a6aa6",
                 DK = "#cfcac3")
rating_text_col <- c(`0` = "white", `1` = "#2b1a10", `2` = "#0d2422", `3` = "white", DK = "#3d3a36")
rating_labels <- c(`0` = "0 Not happening", `1` = "1 Sometimes", `2` = "2 Regularly",
                   `3` = "3 Standard practice", DK = "Don’t know")

section_plain <- c(A = "Raising and managing revenue",
                   B = "Planning, budgeting and spending",
                   C = "Special Health Fund (SHF)")

describe_avg <- function(m) {
  if (is.na(m)) return("no ratings")
  if (m < 1.5) return("mostly “sometimes”")
  if (m < 2)   return("between “sometimes” and “regularly”")
  if (m < 2.5) return("mostly “regularly”")
  "close to “standard practice”"
}

# ---- Item chart -------------------------------------------------------------------

item_chart <- function(s, show_reference = FALSE) {
  it <- s$items %>% left_join(s$reference, by = "item")
  if (s$c_mode == "pending") it <- it %>% filter(section != "C")
  it <- it %>% mutate(denom = n + n_dk)

  # y positions with a gap between sections (top = A1)
  sec_gap <- 0.9
  it <- it %>% mutate(idx = row_number(),
                      y = -(idx + sec_gap * (match(section, c("A", "B", "C")) - 1)))

  seg <- it %>% select(item, y, denom, n0, n1, n2, n3, n_dk) %>%
    pivot_longer(c(n0, n1, n2, n3, n_dk), names_to = "cat", values_to = "k") %>%
    mutate(cat = recode(cat, n0 = "0", n1 = "1", n2 = "2", n3 = "3", n_dk = "DK"),
           cat = factor(cat, levels = c("0", "1", "2", "3", "DK"))) %>%
    arrange(item, cat) %>%
    group_by(item) %>%
    mutate(p = ifelse(denom > 0, k / denom, 0), x1 = cumsum(p), x0 = x1 - p) %>%
    ungroup() %>% filter(k > 0)

  faded <- if (s$c_mode == "vantage") it$item[it$section == "C"] else character(0)
  seg$alpha <- ifelse(seg$item %in% faded, 0.55, 1)

  # Mean panel geometry: 0-3 mapped onto [mx0, mx1]
  mx0 <- 1.10; mx1 <- 1.85
  mpos <- function(v) mx0 + (mx1 - mx0) * v / 3

  sec_hdr <- it %>% group_by(section) %>% summarise(y = max(y) + 0.75, .groups = "drop") %>%
    mutate(label = paste0(section, " · ", section_plain[section],
                          ifelse(section == "C" & s$c_mode == "vantage",
                                 " (your view of the province’s fund)", "")))

  ylab <- setNames(sprintf("%s  %s", it$item, item_short[it$item]), it$y)

  p <- ggplot() +
    # mean panel gridlines
    annotate("segment", x = mpos(0:3), xend = mpos(0:3),
             y = min(it$y) - 0.6, yend = max(it$y) + 0.45,
             colour = c("grey85", "grey85", "grey70", "grey85"), linewidth = 0.3,
             linetype = c("solid", "solid", "dashed", "solid")) +
    geom_rect(data = seg, aes(xmin = x0, xmax = x1, ymin = y - 0.36, ymax = y + 0.36,
                              fill = cat, alpha = alpha),
              colour = "white", linewidth = 0.5) +
    geom_text(data = seg %>% filter(k >= 2),
              aes(x = (x0 + x1) / 2, y = y, label = k, colour = cat),
              size = 2.5, show.legend = FALSE) +
    geom_text(data = sec_hdr, aes(x = 0, y = y, label = label), hjust = 0,
              size = 2.9, fontface = "bold", colour = "grey20")

  if (show_reference) {
    ref <- it %>% filter(!is.na(ref_mean))
    p <- p + geom_segment(data = ref, aes(x = mpos(ref_mean), xend = mpos(ref_mean),
                                          y = y - 0.32, yend = y + 0.32),
                          colour = "grey25", linewidth = 0.6)
  }

  mean_df <- it %>% filter(!is.na(mean))
  p <- p +
    geom_point(data = mean_df, aes(x = mpos(mean), y = y),
               size = 2.6, colour = "#1f2a36", alpha = ifelse(mean_df$item %in% faded, 0.55, 1)) +
    geom_text(data = mean_df, aes(x = mx1 + 0.05, y = y, label = fmt2(mean)),
              hjust = 0, size = 2.6, colour = "grey15", fontface = "bold") +
    annotate("text", x = mpos(0:3), y = min(it$y) - 0.95, label = 0:3, size = 2.4, colour = "grey40") +
    annotate("text", x = 0.5, y = min(it$y) - 0.95, label = "How everyone answered (numbers = people)",
             size = 2.4, colour = "grey40") +
    annotate("text", x = (mx0 + mx1) / 2, y = max(it$y) + 1.45 + 0.3 * 0,
             label = "Average rating (0–3)", size = 2.5, colour = "grey30", fontface = "bold") +
    scale_fill_manual(values = rating_cols, labels = rating_labels, name = NULL, drop = FALSE) +
    scale_colour_manual(values = rating_text_col, guide = "none") +
    scale_alpha_identity() +
    scale_y_continuous(breaks = as.numeric(names(ylab)), labels = unname(ylab),
                       expand = expansion(add = c(0.3, 0.6))) +
    scale_x_continuous(limits = c(0, mx1 + 0.22), expand = c(0, 0)) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 8.5) +
    theme(panel.grid = element_blank(),
          axis.text.x = element_blank(),
          axis.text.y = element_text(size = 7.6, colour = "grey15", hjust = 0),
          legend.position = "top", legend.justification = "left",
          legend.key.size = unit(8, "pt"), legend.text = element_text(size = 7.4),
          legend.margin = margin(0, 0, 0, 0), legend.box.margin = margin(0, 0, -2, 0),
          plot.margin = margin(2, 4, 2, 2))
  if (show_reference)
    p <- p + labs(caption = "Black tick = unweighted average of all other LGUs in the survey (rough reference only; not a ranking).") +
      theme(plot.caption = element_text(size = 6.6, colour = "grey40", hjust = 1))
  p
}

# ---- Phone version of the item chart ---------------------------------------------
# Narrow and tall: wrapped labels, bigger text, and the average printed at the
# end of each bar instead of a separate dot panel. Shown on screens under
# ~760px wide; the A4 version is always used for printing.
item_chart_compact <- function(s) {
  it <- s$items
  if (s$c_mode == "pending") it <- it %>% filter(section != "C")
  it <- it %>% mutate(denom = n + n_dk)
  sec_gap <- 1.1
  it <- it %>% mutate(idx = row_number(),
                      y = -(idx * 1.25 + sec_gap * (match(section, c("A", "B", "C")) - 1)))
  seg <- it %>% select(item, y, denom, n0, n1, n2, n3, n_dk) %>%
    pivot_longer(c(n0, n1, n2, n3, n_dk), names_to = "cat", values_to = "k") %>%
    mutate(cat = recode(cat, n0 = "0", n1 = "1", n2 = "2", n3 = "3", n_dk = "DK"),
           cat = factor(cat, levels = c("0", "1", "2", "3", "DK"))) %>%
    arrange(item, cat) %>% group_by(item) %>%
    mutate(p = ifelse(denom > 0, k / denom, 0), x1 = cumsum(p), x0 = x1 - p) %>%
    ungroup() %>% filter(k > 0)
  faded <- if (s$c_mode == "vantage") it$item[it$section == "C"] else character(0)
  seg$alpha <- ifelse(seg$item %in% faded, 0.55, 1)

  wrap <- function(x, w = 34) vapply(strwrap(x, w, simplify = FALSE), paste, character(1), collapse = "\n")
  ylab <- setNames(wrap(sprintf("%s  %s", it$item, item_short[it$item])), it$y)
  sec_hdr <- it %>% group_by(section) %>% summarise(y = max(y) + 0.95, .groups = "drop") %>%
    mutate(label = paste0(section, " · ", c(A = "Revenue", B = "Planning & spending", C = "SHF")[section],
                          ifelse(section == "C" & s$c_mode == "vantage", " (province’s)", "")))
  mean_df <- it %>% filter(!is.na(mean))

  ggplot() +
    geom_rect(data = seg, aes(xmin = x0, xmax = x1, ymin = y - 0.42, ymax = y + 0.42,
                              fill = cat, alpha = alpha), colour = "white", linewidth = 0.6) +
    geom_text(data = seg %>% filter(k >= 2), aes(x = (x0 + x1) / 2, y = y, label = k, colour = cat),
              size = 3.4, show.legend = FALSE) +
    geom_text(data = mean_df, aes(x = 1.04, y = y, label = fmt2(mean)),
              hjust = 0, size = 3.6, fontface = "bold", colour = "grey15") +
    geom_text(data = sec_hdr, aes(x = 0, y = y, label = label), hjust = 0,
              size = 3.6, fontface = "bold", colour = "grey20") +
    annotate("text", x = 1.04, y = max(it$y) + 2.0, label = "Avg", hjust = 0, size = 3.2, colour = "grey35") +
    scale_fill_manual(values = rating_cols, labels = rating_labels, name = NULL, drop = FALSE) +
    scale_colour_manual(values = rating_text_col, guide = "none") +
    scale_alpha_identity() +
    scale_y_continuous(breaks = as.numeric(names(ylab)), labels = unname(ylab),
                       expand = expansion(add = c(0.5, 0.9))) +
    scale_x_continuous(limits = c(0, 1.24), expand = c(0, 0)) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL, caption = "Numbers inside the bars = number of people.") +
    theme_minimal(base_size = 11) +
    theme(panel.grid = element_blank(), axis.text.x = element_blank(),
          axis.text.y = element_text(size = 9.6, colour = "grey15", hjust = 0, lineheight = 0.9),
          legend.position = "none",
          plot.caption = element_text(size = 8.6, colour = "grey40", hjust = 0),
          plot.caption.position = "plot",
          plot.margin = margin(4, 6, 4, 4))
}

plot_to_datauri <- function(p, width = 7.5, height = 4.6, res = 200) {
  f <- tempfile(fileext = ".png")
  on.exit(unlink(f))
  ggsave(f, p, width = width, height = height, dpi = res, bg = "white")
  paste0("data:image/png;base64,", base64enc::base64encode(f))
}

# ---- One-page summary -------------------------------------------------------------

fmt_date <- function(x) format(as.Date(x), "%d %b %Y")

build_summary_page <- function(s, show_reference = FALSE, prepared = Sys.Date(),
                               cfg = rat_config) {
  info <- s$info
  msgs <- key_messages(s)
  qs   <- check_items(s)

  when <- if (is.na(s$first)) "—" else {
    a <- format(as.Date(s$first), "%B %Y"); b <- format(as.Date(s$last), "%B %Y")
    if (a == b) a else paste(a, "to", b)
  }

  sec_tile <- function(code) {
    row <- s$sections %>% filter(section == code)
    m <- if (nrow(row)) row$mean else NA
    muted <- code == "C" && s$c_mode != "own"
    val <- if (code == "C" && s$c_mode == "pending") "—" else if (is.na(m)) "—" else fmt2(m)
    note <- if (code == "C" && s$c_mode == "vantage") "your view of the province’s fund"
            else if (code == "C" && s$c_mode == "pending") "not shown"
            else describe_avg(m)
    div(class = paste("tile", if (muted) "tile-muted"),
        div(class = "tile-k", section_plain[[code]]),
        div(class = "tile-v", val, if (val != "—") span(class = "tile-of", "out of 3")),
        div(class = "tile-n", note))
  }

  n_rows <- if (s$c_mode == "pending") 16 else 19
  chart_uri_phone <- plot_to_datauri(item_chart_compact(s), width = 4.4,
                                     height = 1.6 + 0.43 * n_rows, res = 170)
  chart_uri <- plot_to_datauri(item_chart(s, show_reference),
                               width = 7.6, height = if (s$c_mode == "pending") 3.8 else 4.3)

  div(class = "rat-page",
    div(class = "pg-head",
      div(class = "pg-kicker", "Rapid Assessment Tool · Quick summary"),
      div(class = "pg-title", info$lgu_name),
      div(class = "pg-sub",
          sprintf("%s%s  ·  %d people answered (%d from Health, %d from other offices)  ·  %s",
                  info$lgu_kind,
                  if (!is.na(info$parent_province) && info$lgu_kind != "Province") paste0(", ", info$parent_province) else "",
                  s$n_usable, s$n_health, s$n_other, when))
    ),
    div(class = "mirror",
        HTML("<b>A mirror, not a grade.</b> This shows how your staff see things. It has not been checked against records and does not rate any office or person.")),
    div(class = "tiles", sec_tile("A"), sec_tile("B"), sec_tile("C")),
    div(class = "chart",
        tags$img(class = "chart-wide", src = chart_uri,
                 alt = "Chart: how everyone answered each of the 19 questions, with the average for each"),
        div(class = "phone-legend", lapply(names(rating_cols), function(k)
          span(class = "pl-item", span(class = "pl-sw", style = paste0("background:", rating_cols[[k]])),
               rating_labels[[k]]))),
        tags$img(class = "chart-phone", src = chart_uri_phone, loading = "lazy",
                 alt = "Chart: how everyone answered each of the 19 questions, with the average for each")),
    div(class = "cols",
      div(class = "col",
        div(class = "h", "Key points"),
        tags$ul(class = "msgs", lapply(msgs, function(m) tags$li(HTML(m))))
      ),
      div(class = "col",
        div(class = "h", "Questions to talk about"),
        tags$ol(class = "qs", lapply(qs, function(it) tags$li(item_question[[it]], span(class = "q-id", paste0(" (", it, ")"))))),
        div(class = "more", HTML(cfg$report_request_text))
      )
    ),
    div(class = "pg-foot",
      span(HTML("<b>Scores:</b> 0 not happening · 1 sometimes · 2 regularly · 3 standard practice. “Don’t know” is left out of averages. See page 2 for how to read this.")),
      span(class = "foot-r", sprintf("LHF2 · %s", format(as.Date(prepared), "%d %b %Y")))
    )
  )
}

build_guide_page <- function(lgu_name = NULL) {
  secs <- guide_sections()
  div(class = "rat-page guide-page",
    div(class = "pg-head",
      div(class = "pg-kicker", "Rapid Assessment Tool · Page 2"),
      div(class = "pg-title", "How to read your RAT summary"),
      if (!is.null(lgu_name)) div(class = "pg-sub", paste("For", lgu_name))),
    div(class = "guide-grid",
      lapply(secs, function(sc) div(class = "g-sec",
        div(class = "h", sc$h), lapply(sc$p, function(t) p(HTML(t))))))
  )
}

# Shrinks the text columns of any page whose content would spill past A4.
# Runs in the app preview and in the downloaded file (before printing).
fit_script <- HTML("
function ratFitPages(){
  if (window.matchMedia && window.matchMedia('screen and (max-width: 760px)').matches) { document.querySelectorAll('.rat-page .cols').forEach(function(c){ c.style.fontSize=''; }); return; }
  document.querySelectorAll('.rat-page').forEach(function(pg){
    var cols = pg.querySelector('.cols'); if(!cols) return;
    var size = 1.0; cols.style.fontSize = '';
    while(cols.scrollHeight > cols.clientHeight + 1 && size > 0.8){
      size -= 0.025; cols.style.fontSize = size + 'em';
      cols.querySelectorAll('li,td,.small').forEach(function(e){ e.style.fontSize = 'inherit'; });
    }
  });
}
window.addEventListener('load', ratFitPages);
window.addEventListener('beforeprint', function(){ setTimeout(ratFitPages, 0); });
window.addEventListener('resize', ratFitPages);
")

# Standalone HTML document (CSS inlined, images embedded) for download/print
standalone_html <- function(pages, title, css_path = file.path("www", "rat_page.css")) {
  css <- paste(readLines(css_path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  # Built as a string: htmltools moves <head> content out when rendering tags$html.
  paste0("<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n",
         "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n",
         "<title>", htmlEscape(title), "</title>\n<style>\n", css, "\n</style>\n</head>\n",
         "<body class=\"standalone\">\n", as.character(pages), "\n<script>", fit_script, "</script>\n</body>\n</html>\n")
}
