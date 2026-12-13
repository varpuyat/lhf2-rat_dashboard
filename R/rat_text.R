# =============================================================================
# rat_text.R — the words LGU readers see.
#
# The dashboard is a QUICK SYNTHESIS: at most four short key points and three
# questions to talk about. Anything longer (item-by-item results, group
# breakdowns, records to check, PCB / 5Ps+I readings) belongs in the full
# report the LGU can request (template: Naga City report, 12 Nov 2026).
#
# Writing rules: short sentences, everyday words, no statistics jargon,
# "mirror, not grade" — describe what people said, never judge the LGU.
# =============================================================================

fmt2 <- function(x) formatC(x, format = "f", digits = 2)

# Everyday names used inside sentences
item_plain <- c(
  A1 = "local revenues", A2 = "planning with all health funds in view",
  A3 = "revenue collection", A4 = "money for new or expanded services",
  A5 = "seeking outside funding", B1 = "clear roles and staff skills",
  B2 = "coordination between offices", B3 = "oversight by leaders",
  B4 = "tracking health spending by fund source", B5 = "health priorities in the budget",
  B6 = "approving the budget on time", B7 = "spending the budget as planned",
  B8 = "procurement on time", B9 = "reconciling financial records",
  B10 = "acting on COA findings", B11 = "using data in decisions",
  C1 = "setting up the SHF", C2 = "Local Health Board oversight of the SHF",
  C3 = "using the SHF on schedule"
)
pl <- function(items) paste0(unname(item_plain[items]), " (", items, ")")
join_and <- function(x) if (length(x) <= 1) x else paste(paste(head(x, -1), collapse = ", "), "and", tail(x, 1))

# One question per item to start a conversation across offices
item_question <- c(
  A1 = "Are local revenues really growing, and is health getting a share?",
  A2 = "Do we plan health spending with all our fund sources in one list?",
  A3 = "Which revenue sources are we not collecting well?",
  A4 = "What stops us from funding new or expanded health services?",
  A5 = "Who looks for outside funding, and how often?",
  B1 = "Does everyone know their role in health planning and budgeting?",
  B2 = "How often do health, budget and finance offices meet?",
  B3 = "What do our leaders and the LHB review and decide on health?",
  B4 = "Can we see how much each fund source spent on health?",
  B5 = "Do our health priorities get funded in the approved budget?",
  B6 = "What delays the approval of the health budget?",
  B7 = "Why is part of the health budget not spent as planned?",
  B8 = "Where do procurement requests slow down?",
  B9 = "How often do our offices reconcile records, and who leads it?",
  B10 = "Are COA findings on health shared and acted on?",
  B11 = "Do we use spending and performance data when we decide?",
  C1 = "Is our SHF formally set up and running? What documents show it?",
  C2 = "What is the LHB's role in the SHF, and does it meet on it?",
  C3 = "Is the SHF spent on the planned programs, on time?"
)

# ---- Key points (max 4) -----------------------------------------------------------

key_messages <- function(s, cfg = rat_config, max_points = 4) {
  it <- s$items
  if (s$c_mode != "own") it <- it %>% filter(section != "C")   # vantage/pending C kept out of headlines
  ok <- it %>% filter(n >= 3, !is.na(mean))
  pts <- list()

  # 1. Weakest
  low <- ok %>% arrange(mean) %>% filter(mean < 2) %>% head(3)
  pts$low <- if (nrow(low))
    sprintf("<b>Seen as weakest:</b> %s.", join_and(pl(low$item)))
  else
    "<b>No item averages below 2.</b> Most people said things happen regularly. Check this against records before relying on it."

  # 2. Strongest
  # SHF items are kept out of "strongest": high SHF ratings can describe plans
  # rather than a working fund (see Naga report, Section 5).
  high <- ok %>% filter(section != "C") %>% arrange(desc(mean)) %>% filter(mean >= 2) %>% head(2)
  if (nrow(high)) pts$high <- sprintf("<b>Seen as strongest:</b> %s.", join_and(pl(high$item)))

  # 3. Health vs other offices — one sentence, the most useful one
  if (s$show_groups && !is.null(s$groups)) {
    g <- s$groups %>% filter(item %in% ok$item, h_n >= 2, o_n >= 2)
    big <- g %>% filter(abs(gap) >= cfg$gap_flag) %>% arrange(desc(abs(gap))) %>% head(2)
    if (nrow(big)) {
      dir <- if (mean(big$gap) < 0) "lower" else "higher"
      pts$groups <- sprintf("<b>Offices see things differently:</b> Health staff rate %s %s than other offices do.",
                            join_and(pl(big$item)), dir)
    } else {
      both_low <- intersect(g %>% arrange(h_mean) %>% head(3) %>% pull(item),
                            g %>% arrange(o_mean) %>% head(3) %>% pull(item))
      if (length(both_low))
        pts$groups <- sprintf("<b>Offices agree:</b> Health staff and other offices both rate %s among the lowest.",
                              join_and(pl(both_low)))
    }
  }

  # 4. Don't know — only the single biggest
  dk <- it %>% filter(dk_share >= cfg$dk_flag_share, n_dk >= 2) %>% arrange(desc(dk_share)) %>% head(1)
  if (nrow(dk))
    pts$dk <- sprintf("<b>Many were unsure</b> about %s: %d of %d said “Don’t know”. This may mean the information is not shared across offices.",
                      pl(dk$item), dk$n_dk, dk$n + dk$n_dk)

  # SHF note (only replaces a weaker point if there is room)
  if (s$c_mode == "vantage")
    pts$shf <- sprintf("<b>Special Health Fund:</b> your LGU is part of the %s SHF, so Section C (faded in the chart) shows how your offices see the province’s fund.",
                       if (is.na(s$info$parent_province[1])) "province’s" else s$info$parent_province[1])
  else if (s$c_mode == "pending")
    pts$shf <- "<b>Special Health Fund:</b> not shown, because the city has not yet decided on its own city-wide health system."

  order <- intersect(c("low", "high", "groups", "dk", "shf"), names(pts))
  pts[head(order, max_points)]
}

# ---- Questions to talk about (max 3) ---------------------------------------------

check_items <- function(s, k = 3) {
  it <- s$items %>% filter(n >= 3, !is.na(mean))
  if (s$c_mode != "own") it <- it %>% filter(section != "C")
  pick <- it %>% arrange(mean) %>% filter(mean < 2) %>% head(2) %>% pull(item)
  if (s$show_groups && !is.null(s$groups)) {
    gg <- s$groups %>% filter(abs(gap) >= rat_config$gap_flag, item %in% it$item) %>%
      arrange(desc(abs(gap))) %>% pull(item)
    pick <- c(pick, setdiff(gg, pick))
  }
  pick <- c(pick, setdiff(it %>% filter(spread == 3) %>% pull(item), pick))
  if (length(pick) < k) pick <- c(pick, setdiff(it %>% arrange(mean) %>% pull(item), pick))
  head(unique(pick), k)
}

# ---- Short guide (page 2 and the "How to read" tab) -------------------------------

guide_sections <- function() list(
  list(h = "What this is",
       p = c("Staff from different offices answered 19 questions about how your LGU plans, funds, spends and accounts for health.",
             "This summary is a <b>mirror, not a grade</b>. It shows what people believe. It has not been checked against records, and it does not rate any office or person.")),
  list(h = "The scores",
       p = c("Each question was answered from 0 to 3:",
             "<b>0</b> Not happening &nbsp;·&nbsp; <b>1</b> Sometimes &nbsp;·&nbsp; <b>2</b> Regularly happens &nbsp;·&nbsp; <b>3</b> Standard practice",
             "An average <b>below 2</b> means several people said “sometimes” or “not happening”. These are not pass marks.")),
  list(h = "Reading the chart",
       p = c("Each bar shows how everyone answered one question. The numbers inside are the number of people. Grey means “Don’t know”.",
             "The number at the end of each row is the average (on a computer it is also shown as a dot). <b>Look at the bar too</b>: the same average can mean everyone agrees, or that people are split.")),
  list(h = "“Don’t know” answers",
       p = c("These are left out of the averages, never counted as zero. Many “Don’t know” answers on one question usually mean the information does not reach every office.")),
  list(h = "Small numbers",
       p = c("When only a few people answered, one or two of them can move an average by half a point. Treat small differences as “about the same”.",
             "To protect respondents, answers are shown only for two groups (Health and other offices), and only when each group has at least three people.")),
  list(h = "How to use it",
       p = c("<b>1.</b> Share it with every office that answered. <b>2.</b> Talk through the questions on page 1. <b>3.</b> Where views differ, ask each office what it sees and why.",
             "Want the detail? Ask the LHF2 team for the <b>full report</b>: results for every question, differences between groups, and which records to check."))
)
