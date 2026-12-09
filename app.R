# =====================================================================
# Data Story 7 - "Instacart's Segments Aren't Real. Its Best Customers Are."
# DATA 608, Fall 2026
#
# Overview first, then the controls, then the individual records:
# the tab order is the argument.
# =====================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(plotly)
library(DT)

# --------------------------------------------------------------- load once
# Read at start up, outside the server, so every visitor shares one copy.
customers   <- read.csv("data/customers.csv",         stringsAsFactors = FALSE)
labels_df   <- read.csv("data/cluster_labels.csv",    stringsAsFactors = FALSE)
shares_wide <- read.csv("data/aisle_shares.csv",      stringsAsFactors = FALSE,
                        check.names = FALSE)
diagnostics <- read.csv("data/diagnostics.csv",       stringsAsFactors = FALSE)
deciles     <- read.csv("data/frequency_deciles.csv", stringsAsFactors = FALSE)
facts_df    <- read.csv("data/facts.csv",             stringsAsFactors = FALSE)
facts       <- setNames(as.list(facts_df$value), facts_df$key)

KS <- 2:8

# Long form of the aisle shares, built once: the profile chart groups it by
# whatever segmentation the reader has chosen.
aisle_long <- shares_wide |>
  pivot_longer(-user_id, names_to = "aisle", values_to = "pct")

aisle_stats <- aisle_long |>
  group_by(aisle) |>
  summarise(mu = mean(pct), sd = sd(pct), .groups = "drop") |>
  mutate(sd = ifelse(sd == 0, 1, sd))

# Share of customers and average position of every cluster, for every
# combination of method, measure and segment count. About 140 rows.
lineage <- do.call(rbind, lapply(c("km", "hc"), function(me) {
  do.call(rbind, lapply(c("share", "count"), function(ms) {
    do.call(rbind, lapply(KS, function(kk) {
      cl <- customers[[paste0(me, "_", ms, "_", kk)]]
      a  <- aggregate(customers[[paste0(ms, "_pc1")]],
                      by = list(cluster = cl), FUN = mean)
      names(a)[2] <- "mean_pc1"
      a$method <- me; a$measure <- ms; a$k <- kk
      a
    }))
  }))
}))
lineage <- merge(lineage, labels_df, by = c("method", "measure", "k", "cluster"))

depts <- sort(unique(customers$top_dept))

# On raw counts the segments are basket-size tiers. They should be listed in
# size order rather than by how many customers fall in each.
TIERS <- c("Very light", "Light", "Lighter mid", "Middling", "Busy",
           "Heavy", "Very heavy", "Heaviest")

# ------------------------------------------------------------------ styling
# Okabe-Ito, reordered so the strongest contrasts come first. The palette's
# yellow is replaced with a darker gold, which holds up on a white background.
PAL <- c("#009E73", "#E69F00", "#0072B2", "#CC79A7",
         "#D55E00", "#56B4E9", "#8B5A00", "#333333")

theme_set(
  theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 12.5,
                                margin = margin(b = 5)),
      plot.subtitle = element_text(size = 9.5, colour = "grey30",
                                   margin = margin(b = 10)),
      plot.title.position = "plot",
      plot.margin = margin(t = 4, r = 12, b = 2, l = 4),
      legend.position = "bottom",
      legend.title = element_blank(),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 10)
    )
)

wrap <- function(x, n = 78) paste(strwrap(x, width = n), collapse = "\n")

# One axis labeller for both panels of a free-scale facet: small numbers keep
# a decimal, large ones do not, so "10" never appears twice on one axis.
smart_lab <- function(x) {
  big <- suppressWarnings(max(abs(x), na.rm = TRUE))
  comma(x, accuracy = if (is.finite(big) && big >= 100) 1 else 0.1)
}

measure_word <- function(m) {
  if (m == "share") "a share of each basket" else "raw item counts"
}
method_word <- function(m) {
  if (m == "km") "k-means" else "hierarchical (Ward)"
}

value_panels <- function(title, subtitle, point = 2, brk = 1:10) {
  dd <- rbind(
    data.frame(decile = deciles$decile, value = deciles$depth,
               panel = "Items in a typical order"),
    data.frame(decile = deciles$decile, value = deciles$total,
               panel = "Items bought over the year"))
  dd$panel <- factor(dd$panel, levels = c("Items in a typical order",
                                          "Items bought over the year"))
  ggplot(dd, aes(x = decile, y = value)) +
    geom_line(colour = "#0072B2", linewidth = 1) +
    geom_point(colour = "#0072B2", size = point) +
    facet_wrap(~panel, scales = "free_y", ncol = 1) +
    scale_x_continuous(breaks = brk) +
    scale_y_continuous(labels = smart_lab, breaks = breaks_pretty(n = 3),
                       expand = expansion(mult = c(0.18, 0.18))) +
    labs(title = title, subtitle = subtitle,
         x = "Order frequency group (1 = orders least often)", y = NULL)
}

# =====================================================================
# UI
# =====================================================================
ui <- page_navbar(
  title = "Instacart segments",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = TRUE,

  sidebar = sidebar(
    width = 290,
    sliderInput("k", "How many segments to cut the customers into",
                min = 2, max = 8, value = 4, step = 1, ticks = FALSE),
    radioButtons("method", "Clustering method",
                 choices = c("k-means" = "km", "Hierarchical (Ward)" = "hc"),
                 selected = "km"),
    radioButtons("measure", "Measure each basket by",
                 choices = c("Share of the basket" = "share",
                             "Raw item counts" = "count"),
                 selected = "share"),
    hr(),
    sliderInput("minord", "Only customers with at least this many orders",
                min = 4, max = 60, value = 4, step = 2, ticks = FALSE),
    selectInput("dept", "Only customers whose top aisle is in",
                choices = c("Every department" = "all", depts),
                selected = "all"),
    hr(),
    div(class = "small text-muted",
        "The first three controls change what is computed. The last two filter",
        "who is shown. Everything starts on the setting the story was written",
        "for.")
  ),

  # ------------------------------------------------------------- OVERVIEW
  nav_panel(
    "Overview",
    card(
      card_body(
        class = "py-3",
        h4("Instacart's segments aren't real. Its best customers are.",
           class = "mb-2"),
        p(class = "mb-1 small",
          "Cluster 206,209 Instacart customers on what they buy and you get a",
          "tidy set of segments with names: one that buys fresh food, one that",
          "buys packaged snacks, a small one that restocks household goods, a",
          "tiny one that mostly buys wine. The groups really do differ. But the",
          "lines between them are drawn, not found. Move the segment count in",
          "the sidebar, or switch the method, and the lines move with it."),
        p(class = "mb-0 small",
          "One pattern does not move. Customers who order more often buy far",
          "more over a year, while the size of any single order barely changes.",
          "The heaviest fifth of customers account for ",
          strong(paste0(facts$top_fifth_share, "% of every item sold.")),
          "That is the finding worth acting on, and it has nothing to do with",
          "which segment anyone lands in.")
      )
    ),
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(title = "Customers",
                value = comma(facts$n_customers),
                p(class = "small mb-0", "across 3.4 million orders")),
      value_box(title = "Items bought by the heaviest fifth",
                value = paste0(facts$top_fifth_share, "%"),
                p(class = "small mb-0", "volume is extremely concentrated"),
                theme = "success"),
      value_box(title = "Items per order, light to heavy buyers",
                value = "8.7 to 10.2",
                p(class = "small mb-0", "basket depth is nearly flat")),
      value_box(title = "Items per year, light to heavy buyers",
                value = paste0(facts$total_ratio, "x"),
                p(class = "small mb-0", "frequency is what moves"),
                theme = "primary")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Where the segments sit"),
           card_body(
             class = "pt-2",
             div(class = "small text-muted mb-1",
                 textOutput("ov_map_cap", inline = TRUE)),
             plotlyOutput("ov_map", height = "300px"))),
      card(card_header("The pattern that does not move"),
           plotOutput("ov_value", height = "330px"))
    )
  ),

  # ------------------------------------------------------------- SEGMENTS
  nav_panel(
    "Segments",
    layout_columns(
      col_widths = c(7, 5),
      card(card_header(textOutput("seg_map_hdr", inline = TRUE)),
           card_body(
             class = "pt-2",
             div(class = "small text-muted mb-1",
                 textOutput("seg_map_cap", inline = TRUE)),
             plotlyOutput("seg_map", height = "300px"))),
      card(card_header("What makes each segment different"),
           plotOutput("seg_profile", height = "330px"))
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("How the segments split as you raise the count"),
           plotOutput("seg_lineage", height = "315px")),
      card(card_header("Is any of this a real division?"),
           plotOutput("seg_diag", height = "315px"))
    )
  ),

  # ---------------------------------------------------------------- VALUE
  nav_panel(
    "Value",
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Order more often, or fill a bigger cart?"),
           plotOutput("val_panels", height = "470px")),
      card(card_header("Taste against frequency"),
           plotOutput("val_grid", height = "470px"))
    )
  ),

  # ------------------------------------------------------------ CUSTOMERS
  nav_panel(
    "Customers",
    card(
      card_header("The individual records behind every chart"),
      card_body(
        class = "overflow-auto",
        div(class = "d-flex justify-content-between align-items-center mb-2",
            div(class = "small text-muted",
                textOutput("cus_note", inline = TRUE)),
            downloadButton("cus_dl", "Download these rows (.csv)",
                           class = "btn-sm btn-outline-secondary")),
        DT::DTOutput("cus_table")
      )
    )
  ),

  # ---------------------------------------------------------------- ABOUT
  nav_panel(
    "About",
    card(
      card_body(
        class = "overflow-auto",
        h4("What this app is"),
        p("Instacart released an anonymised log of 3.4 million grocery orders",
          "placed by 206,209 customers. Each customer here is summarised by how",
          "many of their items came from each of the 134 store aisles, how many",
          "orders they placed, and how many items they bought in total. The",
          "question the app asks is the one any retailer asks: are there real",
          "kinds of customer in here, and which of them are worth chasing?"),
        p("The static version of this analysis had to pick one answer. It chose",
          "four segments found by k-means on basket shares, then argued that",
          "those segments were not natural divisions. The argument is more",
          "convincing when you can test it yourself, which is what the controls",
          "are for. Raise the segment count and watch the names and the borders",
          "change. Switch from k-means to hierarchical clustering and watch them",
          "change again, differently. Switch the measure from basket share to",
          "raw item counts and watch the taste segments collapse into nothing",
          "but basket size tiers, because on raw counts the first component",
          paste0("tracks basket size at a correlation of ",
                 facts$corr_pc1_basket_count, ", against ",
                 facts$corr_pc1_basket_share, " on shares."),
          "Each of those is a question the single static figure could not",
          "answer, because each one needed a different model fitted."),
        p("The one thing that survives every setting is on the Value tab.",
          "Customers sorted into ten groups by order frequency barely differ in",
          "how many items a single order holds, going from",
          paste0(facts$depth_light, " to ", facts$depth_heavy, " items,"),
          "while the amount they buy over the year rises about",
          paste0(facts$total_ratio, " times over."),
          "The correlation between how often a customer orders and how deep",
          paste0("their basket is runs to only ", facts$corr_orders_ipo, "."),
          "So the lever is order frequency, and the segment label is the wrong",
          "thing to target: a customer near a border will be labelled",
          "differently under half the settings in this app, but their frequency",
          "group is the same in all of them."),
        hr(),
        h4("How to use it"),
        p("The tabs run in the order of the argument. Overview states the",
          "finding at the settings it was written for. Segments is where you",
          "test it: the three computed controls refit the model, so each move",
          "is a new clustering rather than a filter on an old one. Value holds",
          "the part that does not depend on any of those choices. Customers",
          "gives the underlying records, searchable and sortable, with a",
          "download button, so any claim on the other tabs can be traced to the",
          "people it came from."),
        hr(),
        h4("Data and method"),
        tags$ul(
          tags$li(strong("Source."), "The Instacart Online Grocery Shopping",
                  "Dataset 2017, as distributed for this course: a per customer",
                  "aisle matrix, the order log, and the aisle, department and",
                  "product tables."),
          tags$li(strong("Components."), "Principal components on the 134 aisle",
                  "columns, standardised, keeping ten components for the",
                  "clustering and plotting the first two. Both the basket share",
                  "and the raw count versions are computed."),
          tags$li(strong("Clustering."), "k-means with 25 restarts, fitted on",
                  "all 206,209 customers for every segment count from two to",
                  "eight. Hierarchical clustering uses Ward linkage on Euclidean",
                  "distances and is fitted on the 8,000 customer sample, because",
                  "the distance matrix for the full set does not fit in memory.",
                  "Segments are named after the aisle they over index on most,",
                  "except on raw counts, where they are named by basket size,",
                  "since an aisle name there would imply a pattern that is not",
                  "present."),
          tags$li(strong("Sampling."), "Charts and the record table draw a fixed",
                  "random sample of 8,000 customers, seeded so it never changes,",
                  "so that every control responds instantly. The headline",
                  "figures on the Overview tab, the segment percentages, and the",
                  "frequency groups are computed on all 206,209 customers."),
          tags$li(strong("Separation score."), "The silhouette width, averaged",
                  "over 5,000 customers. The dashed reference line is the same",
                  "score for five synthetic, genuinely separated blobs, which is",
                  "what a real division looks like."),
          tags$li(strong("Left out."), "The seven day of week columns. They are",
                  "documented as counts of orders, but they sum exactly to each",
                  "customer's item total and run about ten times their real",
                  "order count, so they are items counted by day. Including them",
                  "would have fed basket size back into a model built to set it",
                  "aside. Recency, the third leg of the usual RFM framework, is",
                  "not available: the data gives no fixed reference date."),
          tags$li(strong("Colour."), "Okabe-Ito for segments, with the palette's",
                  "yellow darkened so it survives on a white background; viridis",
                  "wherever the colour stands for a number.")
        ),
        p(class = "small text-muted mb-0",
          "Built with shiny, bslib, ggplot2, plotly and DT.",
          "Kevin Velasquez, DATA 608, CUNY SPS, Fall 2026.")
      )
    )
  ),

  nav_spacer(),
  nav_item(tags$span(class = "navbar-text small",
                     "Data Story 7 - DATA 608"))
)

# =====================================================================
# SERVER
# =====================================================================
server <- function(input, output, session) {

  # One reactive does the joining, and every output reads from it. Without
  # this the same join would run once per chart on every control change.
  cust <- reactive({
    me <- input$method; ms <- input$measure; kk <- input$k
    d <- customers
    d$cluster <- d[[paste0(me, "_", ms, "_", kk)]]
    d$pc1 <- d[[paste0(ms, "_pc1")]]
    d$pc2 <- d[[paste0(ms, "_pc2")]]
    lab <- labels_df[labels_df$method == me &
                     labels_df$measure == ms &
                     labels_df$k == kk, c("cluster", "label", "pct")]
    lab <- if (ms == "count" && all(lab$label %in% TIERS)) {
      lab[order(match(lab$label, TIERS)), ]
    } else {
      lab[order(-lab$pct), ]
    }
    d <- merge(d, lab, by = "cluster", all.x = TRUE)
    d$label <- factor(d$label, levels = lab$label)
    d
  })

  # The filters are a separate node, so changing a filter does not redo the join.
  cust_f <- reactive({
    d <- cust()
    d <- d[d$n_orders >= input$minord, ]
    if (!identical(input$dept, "all")) d <- d[d$top_dept == input$dept, ]
    d
  })

  # ------------------------------------------------------------ cluster map
  # Built natively in plotly rather than through ggplotly(): the ggplot to
  # plotly translation breaks on ggplot2 4.x, and this avoids that layer
  # entirely while giving the same hover behaviour.
  make_map <- function(d) {
    d$tip <- paste0(
      "Customer ", d$user_id,
      "<br>Segment: ", d$label,
      "<br>Orders: ", d$n_orders,
      "<br>Items: ", d$items,
      "<br>Items per order: ", d$items_per_order,
      "<br>Top aisle: ", d$top_aisle)
    lv <- levels(d$label)
    plot_ly(d, x = ~pc1, y = ~pc2, color = ~label,
            colors = setNames(PAL[seq_along(lv)], lv),
            type = "scatter", mode = "markers",
            text = ~tip, hoverinfo = "text",
            marker = list(size = 5, opacity = 0.5,
                          line = list(width = 0))) |>
      layout(
        margin = list(t = 12, b = 92, l = 58, r = 14),
        xaxis = list(title = list(text = "First component", standoff = 14),
                     zeroline = FALSE, gridcolor = "#ebebeb"),
        yaxis = list(title = list(text = "Second component"),
                     zeroline = FALSE, gridcolor = "#ebebeb"),
        plot_bgcolor = "white", paper_bgcolor = "white",
        legend = list(orientation = "h", x = 0, y = -0.26,
                      font = list(size = 11))) |>
      config(displayModeBar = FALSE)
  }

  output$ov_map <- renderPlotly({
    d <- cust_f()
    validate(need(nrow(d) > 0, "No customers match those filters."))
    make_map(d)
  })

  output$ov_map_cap <- renderText({
    sprintf(paste("Each dot is one of %s sampled customers, placed by what they",
                  "buy. Hover for that customer's record."),
            comma(nrow(cust_f())))
  })

  output$seg_map_hdr <- renderText({
    sprintf("%d segments, %s, baskets measured as %s",
            input$k, method_word(input$method), measure_word(input$measure))
  })

  output$seg_map_cap <- renderText({
    sprintf(paste("%s customers shown, placed by what they buy. Hover any dot",
                  "for that customer's record."),
            comma(nrow(cust_f())))
  })

  output$seg_map <- renderPlotly({
    d <- cust_f()
    validate(need(nrow(d) > 0, "No customers match those filters."))
    make_map(d)
  })

  # --------------------------------------------------------- segment profile
  # A heatmap rather than one small panel per segment: it stays readable at
  # eight segments, and grouping the rows by where each aisle peaks gives the
  # blocked look of a clustered heatmap.
  output$seg_profile <- renderPlot({
    d <- cust_f()
    validate(need(nrow(d) > 20, "Too few customers match those filters."))

    prof <- aisle_long |>
      inner_join(d[, c("user_id", "label")], by = "user_id") |>
      group_by(label, aisle) |>
      summarise(m = mean(pct), .groups = "drop") |>
      inner_join(aisle_stats, by = "aisle") |>
      mutate(z = (m - mu) / sd)

    # three per segment, then trimmed to the strongest fifteen rows so the
    # chart stays readable when the reader asks for eight segments
    keep <- prof |>
      group_by(label) |>
      slice_max(z, n = 3, with_ties = FALSE) |>
      ungroup() |>
      group_by(aisle) |>
      summarise(best = max(z), .groups = "drop") |>
      slice_max(best, n = 15, with_ties = FALSE) |>
      pull(aisle)

    pk <- prof |>
      filter(aisle %in% keep) |>
      group_by(aisle) |>
      slice_max(z, n = 1, with_ties = FALSE) |>
      ungroup() |>
      transmute(aisle, peak = as.integer(label), peak_z = z)

    hm <- prof |>
      filter(aisle %in% keep) |>
      inner_join(pk, by = "aisle") |>
      arrange(desc(peak), peak_z) |>
      mutate(aisle = factor(aisle, levels = unique(aisle)))

    lim <- max(abs(hm$z))
    ggplot(hm, aes(x = label, y = aisle, fill = z)) +
      geom_tile(colour = "white", linewidth = 0.7) +
      scale_fill_gradient2(low = "#D55E00", mid = "white", high = "#0072B2",
                           midpoint = 0, limits = c(-lim, lim),
                           name = "Standard deviations from the average basket") +
      scale_x_discrete(labels = function(x) {
        x <- ifelse(nchar(x) > 15, paste0(substr(x, 1, 14), "."), x)
        vapply(x, function(s) paste(strwrap(s, 9), collapse = "\n"), character(1))
      }) +
      labs(subtitle = wrap(paste(
             "Standard deviations from the average customer, for the three aisles",
             "each segment leans on most. Blue is more than average, orange less."),
             66),
           x = NULL, y = NULL) +
      guides(fill = guide_colourbar(title.position = "top", barheight = 0.6,
                                    barwidth = 13, title.hjust = 0)) +
      theme(axis.text.y = element_text(size = 8),
            axis.text.x = element_text(size = 7.5, lineheight = 0.9),
            panel.grid = element_blank(),
            legend.position = "bottom",
            legend.title = element_text(size = 8.5, colour = "grey30"),
            legend.text = element_text(size = 8),
            legend.margin = margin(t = -6))
  }, res = 96)

  # ---------------------------------------- how the segments split with k
  output$seg_lineage <- renderPlot({
    ln <- lineage[lineage$method == input$method &
                  lineage$measure == input$measure, ]
    ln <- ln[order(ln$k, ln$mean_pc1), ]
    ln$rel <- (rank(ln$mean_pc1) - 1) / max(nrow(ln) - 1, 1)
    short <- ifelse(nchar(ln$label) > 14,
                    paste0(substr(ln$label, 1, 13), "."), ln$label)
    ln$txt <- ifelse(
      ln$k == input$k & ln$pct >= 15,
      paste0(vapply(short, function(s) paste(strwrap(s, 11), collapse = "\n"),
                    character(1)),
             "\n", round(ln$pct), "%"), "")
    ln$ink <- ifelse(ln$rel > 0.62, "grey10", "white")
    xi <- match(input$k, KS)

    ggplot(ln, aes(x = factor(k), y = pct, fill = rel)) +
      geom_col(width = 0.78, colour = "white", linewidth = 0.3) +
      annotate("rect", xmin = xi - 0.46, xmax = xi + 0.46,
               ymin = -0.8, ymax = 100.8,
               fill = NA, colour = "#D55E00", linewidth = 1) +
      geom_text(aes(label = txt, colour = ink),
                position = position_stack(vjust = 0.5), size = 2.9,
                lineheight = 0.95) +
      scale_colour_identity() +
      scale_fill_viridis_c(option = "mako", begin = 0.16, end = 0.9, guide = "none") +
      scale_y_continuous(labels = percent_format(scale = 1),
                         expand = expansion(mult = c(0.02, 0.03))) +
      labs(title = "The segments reshuffle every time you change the count",
           subtitle = wrap(paste(
             "Each column splits the whole customer base a different number of",
             "ways. Shading is the segment's average position on the first",
             "component, so a band that keeps its colour is roughly the same",
             "customers being divided again. Your setting is outlined; its",
             "segments are named."), 82),
           x = "Number of segments", y = "Share of customers")
  }, res = 96)

  # ----------------------------------------------------------- diagnostics
  output$seg_diag <- renderPlot({
    dg <- diagnostics[diagnostics$measure == input$measure, ]
    ref <- as.numeric(facts$ref_silhouette)
    lv <- c("Spread inside the segments (looking for a kink)",
            "Separation score (0 means segments overlap)")

    dd <- rbind(
      data.frame(k = dg$k, value = dg$within_ss, panel = lv[1]),
      data.frame(k = dg$k, value = dg$silhouette, panel = lv[2]))
    dd$panel <- factor(dd$panel, levels = lv)
    refline <- data.frame(panel = factor(lv[2], levels = lv), y = ref)

    ggplot(dd, aes(x = k, y = value)) +
      geom_hline(data = refline, aes(yintercept = y),
                 linetype = "dashed", colour = "#8B5A00", linewidth = 0.6) +
      geom_text(data = refline, aes(x = 5, y = y, label = "real groups score here"),
                vjust = 1.8, size = 3.1, colour = "#8B5A00") +
      geom_line(colour = "#0072B2", linewidth = 0.9) +
      geom_point(colour = "#0072B2", size = 2) +
      geom_point(data = dd[dd$k == input$k, ], colour = "#D55E00", size = 3.6) +
      facet_wrap(~panel, scales = "free_y", ncol = 1) +
      scale_x_continuous(breaks = KS) +
      scale_y_continuous(labels = smart_lab,
                         expand = expansion(mult = c(0.12, 0.28))) +
      labs(title = "Neither check picks a number of segments",
           subtitle = wrap(paste(
             "The spread falls smoothly with no kink, and the separation score",
             "never approaches the dashed reference. The orange dot is your",
             "setting. Both use k-means on all 206,209 customers."), 68),
           x = "Number of segments", y = NULL)
  }, res = 96)

  # ---------------------------------------------------------------- value
  output$ov_value <- renderPlot({
    value_panels(
      "Ordering more often, not buying more at once",
      wrap(paste("Ten groups by order frequency, each panel on its own axis:",
                 "the typical order barely grows while the yearly total",
                 "multiplies."), 62),
      point = 1.8, brk = c(1, 5, 10))
  }, res = 96)

  output$val_panels <- renderPlot({
    value_panels(
      "Frequency makes a customer valuable, basket size does not",
      wrap(sprintf(paste(
        "Customers in ten equal groups by how often they order. Each panel has",
        "its own axis, because the two quantities differ by a factor of about",
        "%s. The typical order grows by a fifth across the whole range; the",
        "yearly total grows about %s times over."),
        facts$total_ratio, facts$total_ratio), 66))
  }, res = 96)

  output$val_grid <- renderPlot({
    d <- cust_f()
    validate(need(nrow(d) > 50, "Too few customers match those filters."))
    d$band <- factor(ntile(d$n_orders, 3),
                     labels = c("Occasional", "Regular", "Frequent"))
    g <- d |>
      group_by(label, band) |>
      summarise(items = sum(items), .groups = "drop") |>
      mutate(pct = 100 * items / sum(items))
    g$ink <- ifelse(g$pct > max(g$pct) * 0.6, "grey10", "white")
    tops <- g[order(-g$pct), ][1:2, ]

    ggplot(g, aes(x = band, y = label, fill = pct)) +
      geom_tile(colour = "white", linewidth = 1.2) +
      geom_text(aes(label = sprintf("%.0f%%", pct), colour = ink), size = 4) +
      scale_colour_identity() +
      scale_fill_viridis_c(option = "viridis", guide = "none") +
      labs(title = wrap(sprintf(
             "Frequent %s and frequent %s buyers are %.0f%% of everything sold",
             tolower(as.character(tops$label[1])),
             tolower(as.character(tops$label[2])),
             sum(tops$pct)), 54),
           subtitle = wrap(paste(
             "Share of all items bought by the customers shown, split by segment",
             "and by how often they order. Volume concentrates in the frequent",
             "column whichever way the segments are drawn."), 62),
           x = "How often they order", y = NULL)
  }, res = 96)

  # ------------------------------------------------------------- records
  output$cus_note <- renderText({
    sprintf(paste("%s of the 8,000 sampled customers match. Labels come from %s",
                  "on %d segments, baskets measured as %s."),
            comma(nrow(cust_f())), method_word(input$method), input$k,
            measure_word(input$measure))
  })

  tbl <- reactive({
    d <- cust_f()
    data.frame(
      Customer = d$user_id,
      Segment = as.character(d$label),
      Orders = d$n_orders,
      Items = d$items,
      `Items per order` = d$items_per_order,
      `Top aisle` = d$top_aisle,
      Department = d$top_dept,
      check.names = FALSE
    )
  })

  output$cus_table <- DT::renderDT({
    DT::datatable(tbl(), rownames = FALSE, filter = "top",
                  options = list(pageLength = 8, scrollX = TRUE,
                                 order = list(list(2, "desc"))))
  })

  output$cus_dl <- downloadHandler(
    filename = function() {
      sprintf("instacart_customers_%s_%s_k%d.csv",
              input$method, input$measure, input$k)
    },
    content = function(file) write.csv(tbl(), file, row.names = FALSE)
  )

  # These two start empty, so an inline span has no size on a tab that has not
  # been opened yet and Shiny keeps the output suspended. Opt them out.
  for (id in c("cus_note", "seg_map_hdr", "seg_map_cap", "ov_map_cap")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }
}

shinyApp(ui, server)
