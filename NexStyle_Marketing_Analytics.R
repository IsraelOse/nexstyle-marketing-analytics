###############################################################################
# NexStyle Marketing Analytics Activity  |  Week 9
# Customer Journey | Channels | Devices | SEO | SEM | Future Marketing Technology
#
# Author  : Israel Obokohwo  (NF1041893)
# Software: R with the dplyr / ggplot2 stack
#
# PURPOSE
#   End-to-end marketing analytics workflow for NexStyle, a Canadian online
#   fashion and lifestyle retailer. Answers Parts 1 to 13 of the activity brief
#   and extends the brief where standard practice requires it:
#
#     - every rate carries a confidence interval, because 500 sessions split
#       five ways produces cells too small to rank on point estimates alone
#     - the funnel is decomposed by device, which is where the aggregate
#       average hides the most actionable finding in the dataset
#     - channel effects are estimated with adjustment for customer type and
#       device, so that a channel's raw advantage is separated from its mix
#     - the SEO opportunity model uses a click curve fitted to NexStyle's own
#       data rather than a flat benchmark
#     - paid search is judged on contribution profit at a stated gross margin,
#       because return on ad spend alone cannot say whether a campaign is
#       profitable
#
# HOW TO RUN
#   Open in RStudio, adjust PROJECT_DIR if needed, source (Ctrl + Shift + S).
#
# OUTPUTS
#   figures/                PNG figures used in the report
#   output/                 CSV result tables
#   nexstyle_results.rds    all objects consumed by the RMarkdown report
###############################################################################


## ---------------------------------------------------------------------------
## 0. SETUP
## ---------------------------------------------------------------------------

PROJECT_DIR <- "C:/Users/israe/Desktop/Week 9 - Marketing Analytics"

required_pkgs <- c("dplyr", "tidyr", "ggplot2", "scales")
to_install <- required_pkgs[!vapply(required_pkgs, requireNamespace,
                                    logical(1), quietly = TRUE)]
if (length(to_install) > 0) {
  install.packages(to_install, repos = "https://cloud.r-project.org")
}
invisible(lapply(required_pkgs, library, character.only = TRUE))

options(dplyr.summarise.inform = FALSE, stringsAsFactors = FALSE)

FIG_DIR <- file.path(PROJECT_DIR, "figures")
OUT_DIR <- file.path(PROJECT_DIR, "output")
dir.create(FIG_DIR, showWarnings = FALSE)
dir.create(OUT_DIR, showWarnings = FALSE)

# Assumed gross margin for the paid-search profitability test. Stated openly
# because every ROAS threshold in Part 6 depends on it.
GROSS_MARGIN <- 0.45

brand <- c(navy = "#1F3B5B", teal = "#2E8B94", amber = "#D98B2B",
           rose = "#B5485D", grey = "#8C949E", green = "#4C8C5A",
           sand = "#C9B79C", ink = "#12263A")

theme_nexstyle <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 2,
                                      colour = brand[["navy"]]),
      plot.subtitle    = element_text(colour = brand[["grey"]], size = base_size - 1),
      plot.caption     = element_text(colour = brand[["grey"]], size = base_size - 2,
                                      hjust = 0),
      axis.title       = element_text(colour = brand[["navy"]], size = base_size - 1),
      strip.text       = element_text(face = "bold", colour = brand[["navy"]]),
      panel.grid.minor = element_blank(),
      legend.position  = "bottom",
      legend.title     = element_blank()
    )
}

save_fig <- function(plot, file, width = 9, height = 5.2) {
  ggsave(file.path(FIG_DIR, file), plot, width = width, height = height,
         dpi = 300, bg = "white")
  invisible(file)
}

rule <- function(txt) {
  cat("\n", strrep("=", 78), "\n", txt, "\n", strrep("=", 78), "\n", sep = "")
}

# Wilson score interval. Used everywhere a proportion is reported, because the
# normal approximation is unreliable at these cell sizes.
wilson <- function(x, n, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2); p <- x / n
  d <- 1 + z^2 / n
  centre <- (p + z^2 / (2 * n)) / d
  halfw  <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / d
  data.frame(rate = p * 100, lower = pmax(0, centre - halfw) * 100,
             upper = pmin(1, centre + halfw) * 100)
}


## ---------------------------------------------------------------------------
## 1. DATA IMPORT, QUALITY CHECK AND SCALE RECONCILIATION
## ---------------------------------------------------------------------------

journey <- read.csv(file.path(PROJECT_DIR, "NexStyle_Customer_Journey.csv"))
seo_raw <- read.csv(file.path(PROJECT_DIR, "NexStyle_SEO.csv"))
sem_raw <- read.csv(file.path(PROJECT_DIR, "NexStyle_SEM.csv"))

rule("DATA QUALITY CHECK")

data_quality <- data.frame(
  Check = c("Journey rows", "Journey columns", "Duplicate Customer_ID",
            "Missing values (all three files)",
            "Add-to-cart without product view", "Checkout without add-to-cart",
            "Purchase without checkout", "Revenue recorded without a purchase",
            "Purchase recorded with zero revenue",
            "SEO keywords", "SEM campaigns"),
  Result = c(
    nrow(journey), ncol(journey),
    sum(duplicated(journey$Customer_ID)),
    sum(is.na(journey)) + sum(is.na(seo_raw)) + sum(is.na(sem_raw)),
    sum(journey$Add_to_Cart == 1 & journey$Product_View == 0),
    sum(journey$Checkout    == 1 & journey$Add_to_Cart  == 0),
    sum(journey$Purchase    == 1 & journey$Checkout     == 0),
    sum(journey$Revenue > 0 & journey$Purchase == 0),
    sum(journey$Purchase == 1 & journey$Revenue == 0),
    nrow(seo_raw), nrow(sem_raw))
)
print(data_quality, row.names = FALSE)
cat("\nThe funnel flags are strictly nested and no values are missing,",
    "\nso the data can be analysed as supplied without cleaning.\n")

# The three files are NOT on a common basis. This has to be established before
# any cross-dataset comparison is attempted, and it rules most of them out.
rule("DATASET SCALE RECONCILIATION")

scale_check <- data.frame(
  Dataset = c("Customer journey", "SEO (organic search)", "SEM (paid search)"),
  Unit = c("website session", "keyword", "campaign"),
  Rows = c(nrow(journey), nrow(seo_raw), nrow(sem_raw)),
  Conversions = c(sum(journey$Purchase), sum(seo_raw$Conversions),
                  sum(sem_raw$Conversions)),
  Revenue = c(sum(journey$Revenue), sum(seo_raw$Revenue), sum(sem_raw$Revenue))
)
print(scale_check, row.names = FALSE)

paid_ratio <- sum(sem_raw$Revenue) / sum(journey$Revenue[journey$Channel == "Paid Search"])
organic_ratio <- sum(seo_raw$Revenue) / sum(journey$Revenue[journey$Channel == "Organic"])
cat("\nThe SEM file records", round(paid_ratio), "times the paid-search revenue that appears",
    "\nin the journey file, and the SEO file", round(organic_ratio), "times the organic revenue.",
    "\nThe journey data is a sample of sessions; the SEO and SEM files are full-period",
    "\nplatform exports. Figures from different files must therefore NEVER be added",
    "\ntogether or compared in absolute dollars. Within-file comparisons and rates",
    "\nremain valid, and all conclusions in this analysis are drawn that way.\n")

# Ecommerce benchmark context for the headline rate.
cat("\nNote on the headline conversion rate: at",
    round(sum(journey$Purchase) / nrow(journey) * 100, 1),
    "% this dataset sits far above the\n2 to 4 % typical of live fashion ecommerce.",
    "The most likely explanation is that a row\nrepresents an engaged, deduplicated visitor",
    "rather than a raw session. Rates should\ntherefore be read relative to each other",
    "within this dataset, not against industry\nbenchmarks.\n")


## ---------------------------------------------------------------------------
## PART 1. CUSTOMER JOURNEY PERFORMANCE
## Visit -> Product View -> Add to Cart -> Checkout -> Purchase
## ---------------------------------------------------------------------------

rule("PART 1  CUSTOMER JOURNEY FUNNEL")

funnel_counts <- journey %>%
  summarise(Visitors = n(), Product_Views = sum(Product_View),
            Add_to_Cart = sum(Add_to_Cart), Checkout = sum(Checkout),
            Purchases = sum(Purchase))
print(funnel_counts, row.names = FALSE)

funnel_rates <- funnel_counts %>%
  summarise(
    Visit_to_ProductView_Rate = Product_Views / Visitors      * 100,
    ProductView_to_Cart_Rate  = Add_to_Cart   / Product_Views * 100,
    Cart_to_Checkout_Rate     = Checkout      / Add_to_Cart   * 100,
    Checkout_to_Purchase_Rate = Purchases     / Checkout      * 100,
    Overall_Conversion_Rate   = Purchases     / Visitors      * 100)
cat("\nStage progression rates (%):\n")
print(round(funnel_rates, 2), row.names = FALSE)

STAGES <- c("Website Visit", "Product View", "Add to Cart", "Checkout", "Purchase")
cnt <- as.numeric(unlist(funnel_counts))

funnel_tbl <- data.frame(
  Stage = factor(STAGES, levels = STAGES),
  Customers = cnt,
  Progression_Rate = c(NA, cnt[-1] / cnt[-length(cnt)] * 100),
  Customers_Lost   = c(NA, cnt[-length(cnt)] - cnt[-1]),
  Share_of_Visitors = cnt / cnt[1] * 100
) %>% mutate(Drop_Off_Rate = 100 - Progression_Rate)

# Confidence intervals on each progression rate, using the previous stage as
# the denominator. These are wide enough to matter.
prog_ci <- bind_rows(lapply(2:length(cnt), function(i) {
  w <- wilson(cnt[i], cnt[i - 1])
  data.frame(Hand_Off = paste(STAGES[i - 1], "to", STAGES[i]),
             Successes = cnt[i], Base = cnt[i - 1], w)
}))
cat("\nStage progression with 95% Wilson confidence intervals:\n")
print(prog_ci %>% mutate(across(where(is.numeric), ~round(., 2))), row.names = FALSE)

cat("\nFunnel with drop-off detail:\n")
print(funnel_tbl %>% mutate(across(where(is.numeric), ~round(., 2))), row.names = FALSE)

worst_idx <- which.max(replace(funnel_tbl$Customers_Lost, 1, -Inf))
worst_stage <- paste(funnel_tbl$Stage[worst_idx - 1], "to", funnel_tbl$Stage[worst_idx])
cat("\nLargest single loss:", worst_stage, "|", funnel_tbl$Customers_Lost[worst_idx],
    "customers (", round(funnel_tbl$Drop_Off_Rate[worst_idx], 1), "% drop-off )\n")

aov_overall <- sum(journey$Revenue) / sum(journey$Purchase)
base_rates  <- as.numeric(funnel_rates[1, 1:4]) / 100

stage_uplift <- do.call(rbind, lapply(seq_along(base_rates), function(i) {
  r <- base_rates; r[i] <- min(r[i] + 0.05, 1)
  purch <- funnel_counts$Visitors * prod(r)
  data.frame(Hand_Off = paste(STAGES[i], "to", STAGES[i + 1]),
             Current_Rate = base_rates[i] * 100,
             Extra_Purchases = purch - funnel_counts$Purchases,
             Extra_Revenue = (purch - funnel_counts$Purchases) * aov_overall)
})) %>% arrange(desc(Extra_Revenue))

cat("\nValue of a +5 percentage point improvement at each hand-off",
    "\n(per 500 sessions, average order value $", round(aov_overall, 2), "):\n", sep = "")
print(stage_uplift %>% mutate(across(where(is.numeric), ~round(., 2))), row.names = FALSE)

## --- Figure 1: a true funnel chart, not a bar chart -------------------------
# Each band is a trapezoid whose top width is the stage count and whose bottom
# width is the next stage count, so the taper itself shows the loss.
w <- cnt / cnt[1]
wnext <- c(w[-1], w[length(w)])
funnel_poly <- do.call(rbind, lapply(seq_along(w), function(i) {
  data.frame(id = i, Stage = STAGES[i],
             x = c(-w[i]/2, w[i]/2, wnext[i]/2, -wnext[i]/2),
             y = c(length(w) - i + 1, length(w) - i + 1,
                   length(w) - i, length(w) - i))
}))
funnel_poly$Stage <- factor(funnel_poly$Stage, levels = STAGES)

funnel_lab <- data.frame(
  Stage = factor(STAGES, levels = STAGES),
  y = seq(length(w), 1) - 0.5, Customers = cnt,
  Share = round(cnt / cnt[1] * 100, 1),
  Prog = c(NA, round(funnel_tbl$Progression_Rate[-1], 1)),
  Lost = c(NA, funnel_tbl$Customers_Lost[-1]))

fig_funnel <- ggplot() +
  geom_polygon(data = funnel_poly, aes(x, y, group = id, fill = Stage),
               colour = "white", linewidth = 0.9) +
  geom_text(data = funnel_lab, aes(0, y, label = paste0(Stage, "\n", Customers,
            " customers  (", Share, "% of visitors)")),
            colour = "white", size = 3.7, fontface = "bold", lineheight = 1.15) +
  geom_text(data = funnel_lab %>% filter(!is.na(Prog)),
            aes(0.58, y + 0.5, label = paste0(Prog, "% continue")),
            colour = brand[["navy"]], size = 3.3, hjust = 0, fontface = "bold") +
  geom_text(data = funnel_lab %>% filter(!is.na(Lost)),
            aes(0.58, y + 0.26, label = paste0(Lost, " customers lost")),
            colour = brand[["rose"]], size = 3.1, hjust = 0) +
  scale_fill_manual(values = c(brand[["ink"]], brand[["navy"]], brand[["teal"]],
                               brand[["sand"]], brand[["green"]])) +
  scale_x_continuous(limits = c(-0.55, 1.02)) +
  labs(title = "Figure 1. NexStyle customer journey funnel",
       subtitle = paste0("500 sessions. Overall conversion ",
                         round(funnel_rates$Overall_Conversion_Rate, 1),
                         "%. The widest taper is ", worst_stage, ", losing ",
                         funnel_tbl$Customers_Lost[worst_idx], " customers"),
       x = NULL, y = NULL, caption = "Source: NexStyle_Customer_Journey.csv") +
  theme_void(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 13, colour = brand[["navy"]]),
        plot.subtitle = element_text(colour = brand[["grey"]], size = 10),
        plot.caption = element_text(colour = brand[["grey"]], size = 8, hjust = 0),
        legend.position = "none",
        plot.margin = margin(10, 10, 10, 10))
save_fig(fig_funnel, "fig01_funnel.png", width = 8, height = 5.8)


## ---------------------------------------------------------------------------
## PART 1B. FUNNEL DECOMPOSITION BY DEVICE  (extension beyond the brief)
## The aggregate funnel is an average of three very different experiences.
## ---------------------------------------------------------------------------

rule("PART 1B  FUNNEL BY DEVICE")

device_funnel <- journey %>%
  group_by(Device) %>%
  summarise(Sessions = n(), Product_Views = sum(Product_View),
            Add_to_Cart = sum(Add_to_Cart), Checkout = sum(Checkout),
            Purchases = sum(Purchase), Revenue = sum(Revenue)) %>%
  mutate(Traffic_Share = Sessions / sum(Sessions) * 100,
         View_Rate      = Product_Views / Sessions * 100,
         Cart_Rate      = Add_to_Cart / Product_Views * 100,
         Checkout_Rate  = Checkout / Add_to_Cart * 100,
         Purchase_Rate  = Purchases / Checkout * 100,
         Conversion_Rate = Purchases / Sessions * 100,
         Revenue_per_Session = Revenue / Sessions) %>%
  arrange(desc(Sessions))
print(as.data.frame(device_funnel %>% mutate(across(where(is.numeric), ~round(., 2)))),
      row.names = FALSE)

des <- device_funnel %>% filter(Device == "Desktop")
mob <- device_funnel %>% filter(Device == "Mobile")

# Test each hand-off separately. This is the point of the whole section: the
# devices differ in the lower funnel and are indistinguishable in the upper.
device_tests <- data.frame(
  Hand_Off = c("Visit to Product View", "Product View to Add to Cart",
               "Add to Cart to Checkout", "Checkout to Purchase"),
  Desktop = c(des$View_Rate, des$Cart_Rate, des$Checkout_Rate, des$Purchase_Rate),
  Mobile  = c(mob$View_Rate, mob$Cart_Rate, mob$Checkout_Rate, mob$Purchase_Rate),
  P_Value = c(
    prop.test(c(des$Product_Views, mob$Product_Views), c(des$Sessions, mob$Sessions))$p.value,
    prop.test(c(des$Add_to_Cart, mob$Add_to_Cart), c(des$Product_Views, mob$Product_Views))$p.value,
    prop.test(c(des$Checkout, mob$Checkout), c(des$Add_to_Cart, mob$Add_to_Cart))$p.value,
    prop.test(c(des$Purchases, mob$Purchases), c(des$Checkout, mob$Checkout))$p.value)
) %>% mutate(Gap = Desktop - Mobile,
             Significant = ifelse(P_Value < 0.05, "Yes", "No"))
cat("\nDesktop versus mobile at each hand-off:\n")
print(device_tests %>% mutate(across(where(is.numeric), ~round(., 4))), row.names = FALSE)

# Size the prize: mobile purchases if its lower funnel matched desktop.
mobile_fixed <- mob$Add_to_Cart * (des$Checkout / des$Add_to_Cart) *
                (des$Purchases / des$Checkout)
mobile_gap <- data.frame(
  Metric = c("Mobile sessions", "Mobile purchases today",
             "Mobile purchases if lower funnel matched desktop",
             "Additional purchases per 500 sessions",
             "Additional revenue per 500 sessions",
             "Increase on total observed revenue (%)"),
  Value = c(mob$Sessions, mob$Purchases, round(mobile_fixed, 1),
            round(mobile_fixed - mob$Purchases, 1),
            round((mobile_fixed - mob$Purchases) * aov_overall, 0),
            round((mobile_fixed - mob$Purchases) * aov_overall / sum(journey$Revenue) * 100, 1)))
cat("\nMobile lower-funnel gap:\n")
print(mobile_gap, row.names = FALSE)
cat("\nFor comparison, the best five-point funnel improvement in the table above",
    "\nis worth $", round(stage_uplift$Extra_Revenue[1]),
    ". The mobile checkout gap is worth roughly ",
    round((mobile_fixed - mob$Purchases) * aov_overall / stage_uplift$Extra_Revenue[1], 1),
    " times more.\n", sep = "")

dev_long <- device_funnel %>%
  filter(Device != "Tablet") %>%
  select(Device, `Visit to\nproduct view` = View_Rate,
         `Product view\nto cart` = Cart_Rate,
         `Cart to\ncheckout` = Checkout_Rate,
         `Checkout to\npurchase` = Purchase_Rate) %>%
  pivot_longer(-Device, names_to = "Hand_Off", values_to = "Rate") %>%
  mutate(Hand_Off = factor(Hand_Off, levels = unique(Hand_Off)))

sig_lab <- data.frame(Hand_Off = factor(levels(dev_long$Hand_Off),
                                        levels = levels(dev_long$Hand_Off)),
                      Rate = 96,
                      sig = device_tests$P_Value < 0.05,
                      lab = ifelse(device_tests$P_Value < 0.05,
                                   paste0("gap ", round(device_tests$Gap, 1), "pp*"),
                                   "no difference"))

fig_device <- ggplot(dev_long, aes(Hand_Off, Rate, fill = Device)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.66) +
  geom_text(aes(label = paste0(round(Rate), "%")),
            position = position_dodge(width = 0.72), vjust = -0.5, size = 3.1,
            colour = brand[["navy"]]) +
  geom_text(data = sig_lab, aes(Hand_Off, Rate, label = lab, colour = sig),
            inherit.aes = FALSE,
            size = 3, fontface = "bold", show.legend = FALSE) +
  scale_colour_manual(values = c("TRUE" = brand[["rose"]], "FALSE" = brand[["grey"]])) +
  scale_fill_manual(values = c(Desktop = brand[["navy"]], Mobile = brand[["amber"]])) +
  scale_y_continuous(limits = c(0, 104), expand = c(0, 0),
                     labels = function(x) paste0(x, "%")) +
  labs(title = "Figure 2. The aggregate funnel hides a mobile checkout problem",
       subtitle = paste0("Desktop and mobile are statistically indistinguishable in the upper funnel and diverge sharply after the cart. ",
                         "Mobile is ", round(mob$Traffic_Share), "% of traffic."),
       x = NULL, y = "Progression rate from previous stage",
       caption = "* difference significant at p < 0.05 (two-proportion test). Tablet excluded, n = 27. Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle()
save_fig(fig_device, "fig02_device_funnel.png", height = 5.4)


## ---------------------------------------------------------------------------
## PART 2. MARKETING CHANNEL PERFORMANCE
## ---------------------------------------------------------------------------

rule("PART 2  MARKETING CHANNEL PERFORMANCE")

channel_perf <- journey %>%
  group_by(Channel) %>%
  summarise(Visitors = n(), Purchases = sum(Purchase),
            Conversion_Rate = sum(Purchase) / n() * 100,
            Total_Revenue = sum(Revenue),
            Revenue_per_Visitor = sum(Revenue) / n(),
            Avg_Order_Value = ifelse(sum(Purchase) > 0, sum(Revenue) / sum(Purchase), NA_real_),
            Cart_Rate = sum(Add_to_Cart) / n() * 100,
            Avg_Satisfaction = mean(Satisfaction),
            Returning_Share = mean(Customer_Type == "Returning") * 100,
            Mobile_Share = mean(Device == "Mobile") * 100) %>%
  ungroup() %>%
  mutate(Revenue_Share = Total_Revenue / sum(Total_Revenue) * 100,
         Traffic_Share = Visitors / sum(Visitors) * 100)

# Revenue per visitor is not a primitive. It is conversion rate times average
# order value, and the two components have very different fixes.
channel_perf <- channel_perf %>%
  mutate(RPV_Check = Conversion_Rate / 100 * Avg_Order_Value)

cat("Ranked by revenue per visitor:\n")
print(as.data.frame(channel_perf %>% arrange(desc(Revenue_per_Visitor)) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

# Are these differences real, or sampling noise on 70 to 130 sessions?
chan_chisq <- chisq.test(table(journey$Channel, journey$Purchase))
cat("\nChi-squared test, channel versus purchase: X2 =", round(chan_chisq$statistic, 2),
    ", df =", chan_chisq$parameter, ", p =", format.pval(chan_chisq$p.value, digits = 3), "\n")
cat("Cramer's V =", round(sqrt(chan_chisq$statistic / (nrow(journey) *
      (min(dim(table(journey$Channel, journey$Purchase))) - 1))), 3), "\n")

channel_ci <- journey %>% group_by(Channel) %>%
  summarise(n = n(), x = sum(Purchase)) %>%
  bind_cols(wilson(.$x, .$n)) %>%
  arrange(desc(rate)) %>%
  mutate(CI_Width = upper - lower)
cat("\nChannel conversion with 95% Wilson confidence intervals:\n")
print(as.data.frame(channel_ci %>% mutate(across(where(is.numeric), ~round(., 2)))),
      row.names = FALSE)
cat("\nThe intervals for the middle three channels overlap substantially, so the",
    "\nordering between Organic, Paid Search and Direct is not established by this",
    "\nsample. Only the Email versus Social contrast is unambiguous.\n")

fig_chan_ci <- ggplot(channel_ci, aes(x = reorder(Channel, rate), y = rate)) +
  geom_hline(yintercept = mean(journey$Purchase) * 100, linetype = "dashed",
             colour = brand[["grey"]]) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.18,
                colour = brand[["navy"]], linewidth = 0.7) +
  geom_point(aes(size = n), colour = brand[["teal"]]) +
  geom_text(aes(label = paste0(round(rate, 1), "%")), hjust = -0.9, vjust = -0.9,
            size = 3.2, colour = brand[["navy"]]) +
  coord_flip() +
  scale_size_continuous(range = c(3, 7), guide = "none") +
  scale_y_continuous(limits = c(0, 60), labels = function(x) paste0(x, "%")) +
  labs(title = "Figure 3. Channel conversion rates with 95% confidence intervals",
       subtitle = paste0("Dashed line is the site average of ",
                         round(mean(journey$Purchase) * 100, 1),
                         "%. Point size is sample size. Overlapping intervals cannot be ranked."),
       x = NULL, y = "Conversion rate",
       caption = "Wilson intervals. Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle()
save_fig(fig_chan_ci, "fig03_channel_ci.png", height = 4.6)

chan_long <- channel_perf %>%
  select(Channel, `Traffic share (%)` = Traffic_Share,
         `Revenue share (%)` = Revenue_Share) %>%
  pivot_longer(-Channel)

fig_channel_gap <- ggplot(chan_long, aes(reorder(Channel, value), value, fill = name)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  geom_text(aes(label = paste0(round(value, 1), "%")),
            position = position_dodge(width = 0.7), hjust = -0.15, size = 3.1) +
  coord_flip() +
  scale_fill_manual(values = c(brand[["grey"]], brand[["teal"]])) +
  scale_y_continuous(limits = c(0, 40), expand = c(0, 0)) +
  labs(title = "Figure 4. Traffic share versus revenue share by channel",
       subtitle = "A revenue bar shorter than its traffic bar means the channel is buying volume that does not convert",
       x = NULL, y = "Share of total (%)",
       caption = "Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle()
save_fig(fig_channel_gap, "fig04_channel_share.png")

channel_perf <- channel_perf %>%
  mutate(Label_Nudge = ifelse(Channel == "Paid Search", -7.5, 4.5))

fig_channel_rpv <- ggplot(channel_perf, aes(Conversion_Rate, Avg_Order_Value)) +
  geom_point(aes(size = Visitors, colour = Revenue_per_Visitor), alpha = 0.9) +
  geom_text(aes(y = Avg_Order_Value + Label_Nudge,
                label = paste0(Channel, "\n$", round(Revenue_per_Visitor, 2), "/visitor")),
            size = 3.1, colour = brand[["navy"]], lineheight = 0.95) +
  scale_colour_gradient(low = brand[["grey"]], high = brand[["navy"]],
                        labels = dollar_format(), name = NULL) +
  scale_size_continuous(range = c(4, 12), guide = "none") +
  scale_y_continuous(labels = dollar_format(), limits = c(95, 150)) +
  scale_x_continuous(limits = c(5, 50), labels = function(x) paste0(x, "%")) +
  labs(title = "Figure 5. Revenue per visitor decomposed",
       subtitle = "Revenue per visitor = conversion rate x average order value. The two components need different fixes",
       x = "Conversion rate", y = "Average order value",
       caption = "Bubble size is visitor volume. Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle()
save_fig(fig_channel_rpv, "fig05_channel_map.png", height = 5.4)


## ---------------------------------------------------------------------------
## PART 2B. ADJUSTED CHANNEL AND SEGMENT EFFECTS  (extension beyond the brief)
## Raw channel rates confound the channel with the audience it happens to bring.
## ---------------------------------------------------------------------------

rule("PART 2B  ADJUSTED EFFECTS (LOGISTIC REGRESSION)")

cat("Raw conversion rate by channel and customer type:\n")
print(as.data.frame(journey %>% group_by(Channel, Customer_Type) %>%
        summarise(n = n(), Conv = mean(Purchase) * 100) %>%
        pivot_wider(names_from = Customer_Type, values_from = c(n, Conv)) %>%
        mutate(across(where(is.numeric), ~round(., 1)))), row.names = FALSE)
cat("\nOrganic converts", round(journey %>% filter(Channel=="Organic", Customer_Type=="Returning") %>%
      summarise(mean(Purchase)*100) %>% pull(), 1),
    "% among returning visitors but only",
    round(journey %>% filter(Channel=="Organic", Customer_Type=="New") %>%
      summarise(mean(Purchase)*100) %>% pull(), 1),
    "% among new ones,\nso its headline rate depends heavily on its visitor mix. Email is strong in",
    "\nboth groups, which is a different and more durable kind of strength.\n")

# Engagement variables (pages, minutes) are deliberately excluded. They sit on
# the causal path between channel/device and purchase, so controlling for them
# would absorb the very effects being estimated.
model_adj <- glm(Purchase ~ Channel + Customer_Type + Device,
                 data = journey, family = binomial)
adj_effects <- data.frame(
  Term = names(coef(model_adj)),
  Odds_Ratio = exp(coef(model_adj)),
  Lower = exp(confint.default(model_adj)[, 1]),
  Upper = exp(confint.default(model_adj)[, 2]),
  P_Value = summary(model_adj)$coefficients[, 4]) %>%
  filter(Term != "(Intercept)") %>%
  mutate(Term = gsub("^Channel", "Channel: ", Term),
         Term = gsub("^Customer_Type", "Customer type: ", Term),
         Term = gsub("^Device", "Device: ", Term),
         Significant = ifelse(P_Value < 0.05, "Yes", "No"))
rownames(adj_effects) <- NULL
cat("\nAdjusted odds of purchase (reference: Direct, New customer, Desktop):\n")
print(adj_effects %>% mutate(across(where(is.numeric), ~round(., 3))), row.names = FALSE)

model_null <- glm(Purchase ~ Channel + Customer_Type, data = journey, family = binomial)
lrt <- anova(model_null, model_adj, test = "LRT")
cat("\nLikelihood-ratio test, does device add explanatory power beyond channel",
    "\nand customer type? p =", format.pval(lrt$`Pr(>Chi)`[2], digits = 3), "\n")
cat("Model pseudo R-squared (McFadden):",
    round(1 - model_adj$deviance / model_adj$null.deviance, 3), "\n")

fig_adj <- ggplot(adj_effects, aes(x = reorder(Term, Odds_Ratio), y = Odds_Ratio)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = brand[["grey"]]) +
  geom_errorbar(aes(ymin = Lower, ymax = Upper), width = 0.16,
                colour = brand[["navy"]], linewidth = 0.7) +
  geom_point(aes(colour = Significant), size = 3.2) +
  coord_flip() +
  scale_colour_manual(values = c(Yes = brand[["green"]], No = brand[["grey"]]),
                      labels = c(Yes = "significant at p < 0.05", No = "not significant")) +
  scale_y_log10(breaks = c(0.25, 0.5, 1, 2, 4, 8)) +
  labs(title = "Figure 6. Adjusted effect on the odds of purchase",
       subtitle = "Each effect holds the other two variables constant. Intervals crossing 1 are not distinguishable from no effect",
       x = NULL, y = "Odds ratio (log scale)",
       caption = "Logistic regression, n = 500. Reference group: Direct channel, New customer, Desktop.") +
  theme_nexstyle()
save_fig(fig_adj, "fig06_adjusted_effects.png", height = 5.0)


## ---------------------------------------------------------------------------
## PART 3. NEW VERSUS RETURNING CUSTOMERS
## ---------------------------------------------------------------------------

rule("PART 3  NEW VERSUS RETURNING CUSTOMERS")

customer_type_perf <- journey %>%
  group_by(Customer_Type) %>%
  summarise(Customers = n(), Avg_Pages_Viewed = mean(Pages_Viewed),
            Avg_Session_Minutes = mean(Session_Minutes),
            Conversion_Rate = sum(Purchase) / n() * 100,
            Revenue_per_Customer = sum(Revenue) / n(),
            Total_Revenue = sum(Revenue),
            Avg_Order_Value = ifelse(sum(Purchase) > 0, sum(Revenue)/sum(Purchase), NA_real_),
            Avg_Satisfaction = mean(Satisfaction),
            Cart_Rate = sum(Add_to_Cart) / n() * 100) %>%
  ungroup() %>%
  mutate(Revenue_Share = Total_Revenue / sum(Total_Revenue) * 100,
         Customer_Share = Customers / sum(Customers) * 100)
print(as.data.frame(customer_type_perf %>% mutate(across(where(is.numeric), ~round(., 2)))),
      row.names = FALSE)

ret <- customer_type_perf %>% filter(Customer_Type == "Returning")
new <- customer_type_perf %>% filter(Customer_Type == "New")

ct_test <- prop.test(c(sum(journey$Purchase[journey$Customer_Type == "Returning"]),
                       sum(journey$Purchase[journey$Customer_Type == "New"])),
                     c(ret$Customers, new$Customers))
cat("\nDifference in conversion rate:",
    round(ret$Conversion_Rate - new$Conversion_Rate, 1), "percentage points, 95% CI [",
    round(ct_test$conf.int[1] * 100, 1), ",", round(ct_test$conf.int[2] * 100, 1), "], p =",
    format.pval(ct_test$p.value, digits = 3), "\n")

retention_gap <- data.frame(
  Metric = c("Conversion rate", "Revenue per customer", "Add-to-cart rate",
             "Pages viewed", "Session minutes", "Satisfaction score",
             "Average order value"),
  New = c(new$Conversion_Rate, new$Revenue_per_Customer, new$Cart_Rate,
          new$Avg_Pages_Viewed, new$Avg_Session_Minutes, new$Avg_Satisfaction,
          new$Avg_Order_Value),
  Returning = c(ret$Conversion_Rate, ret$Revenue_per_Customer, ret$Cart_Rate,
                ret$Avg_Pages_Viewed, ret$Avg_Session_Minutes, ret$Avg_Satisfaction,
                ret$Avg_Order_Value)) %>%
  mutate(Multiple = Returning / New)
cat("\nReturning relative to new:\n")
print(retention_gap %>% mutate(across(where(is.numeric), ~round(., 2))), row.names = FALSE)

# The mix scenario is presented as an accounting identity, not a causal forecast.
mix_shift <- data.frame(Returning_Share = c(ret$Customer_Share, seq(45, 60, by = 5))) %>%
  mutate(Expected_Revenue = 500 * ((Returning_Share/100) * ret$Revenue_per_Customer +
                                   (1 - Returning_Share/100) * new$Revenue_per_Customer),
         Uplift_vs_Today = Expected_Revenue - sum(journey$Revenue),
         Uplift_Percent = Uplift_vs_Today / sum(journey$Revenue) * 100)
cat("\nRevenue per 500 sessions at different returning-visitor mixes:\n")
print(mix_shift %>% mutate(across(where(is.numeric), ~round(., 2))), row.names = FALSE)
cat("\nCaution: this holds each group's observed behaviour constant. Returning\n",
    "visitors are self-selected, since they are the subset of past visitors who\n",
    "chose to come back. Converting a marginal new visitor into a returning one\n",
    "will not reproduce the full ", round(ret$Conversion_Rate/new$Conversion_Rate, 1),
    "-fold gap. The scenario sizes the direction\n",
    "and order of magnitude of the prize, not the achievable outcome.\n", sep = "")

ct_long <- customer_type_perf %>%
  select(Customer_Type, `Conversion rate (%)` = Conversion_Rate,
         `Add-to-cart rate (%)` = Cart_Rate, `Pages viewed` = Avg_Pages_Viewed,
         `Session minutes` = Avg_Session_Minutes,
         `Revenue per customer ($)` = Revenue_per_Customer) %>%
  pivot_longer(-Customer_Type)

fig_ct <- ggplot(ct_long, aes(Customer_Type, value, fill = Customer_Type)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(value, 1)), vjust = -0.5, size = 3.1, colour = brand[["navy"]]) +
  facet_wrap(~name, scales = "free_y", nrow = 1) +
  scale_fill_manual(values = c(New = brand[["grey"]], Returning = brand[["teal"]])) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Figure 7. New versus returning customer behaviour",
       subtitle = paste0("Returning visitors add to cart on ", round(ret$Cart_Rate),
                         "% of sessions against ", round(new$Cart_Rate),
                         "% for new visitors, which links retention directly to the Part 1 funnel leak"),
       x = NULL, y = NULL, caption = "Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle() + theme(legend.position = "none")
save_fig(fig_ct, "fig07_new_vs_returning.png", height = 4.3)


## ---------------------------------------------------------------------------
## PART 4. SEO PERFORMANCE
## ---------------------------------------------------------------------------

rule("PART 4  SEO KEYWORD PERFORMANCE")

seo <- seo_raw %>%
  mutate(CTR = Clicks / Impressions * 100,
         Conversion_Rate = Conversions / Clicks * 100,
         Revenue_per_Click = Revenue / Clicks,
         Revenue_per_1k_Impressions = Revenue / Impressions * 1000,
         Position_Band = cut(Position, breaks = c(0, 3, 5, 8, Inf),
                             labels = c("Positions 1-3", "Positions 4-5",
                                        "Positions 6-8", "Beyond position 8")))

cat("All keywords, ranked by revenue:\n")
print(as.data.frame(seo %>% arrange(desc(Revenue)) %>%
        select(Keyword, Impressions, Clicks, Position, CTR, Conversions,
               Conversion_Rate, Revenue, Revenue_per_Click) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

seo_totals <- seo %>% summarise(
  Impressions = sum(Impressions), Clicks = sum(Clicks), Conversions = sum(Conversions),
  Revenue = sum(Revenue), Blended_CTR = sum(Clicks)/sum(Impressions)*100,
  Blended_Conv_Rate = sum(Conversions)/sum(Clicks)*100,
  Blended_RPC = sum(Revenue)/sum(Clicks))
cat("\nSEO portfolio totals:\n"); print(round(seo_totals, 2), row.names = FALSE)

ctr_by_band <- seo %>% group_by(Position_Band) %>%
  summarise(Keywords = n(), Avg_Position = mean(Position), Avg_CTR = mean(CTR),
            Avg_Conv_Rate = mean(Conversion_Rate), Avg_RPC = mean(Revenue_per_Click),
            Revenue = sum(Revenue))
cat("\nPerformance by search-position band:\n")
print(as.data.frame(ctr_by_band %>% mutate(across(where(is.numeric), ~round(., 2)))),
      row.names = FALSE)

seo_star <- seo %>% arrange(desc(Revenue)) %>% slice(1)
seo_weak <- seo %>% arrange(Revenue_per_1k_Impressions) %>% slice(1)
cat("\nStrongest performer:", seo_star$Keyword, "| Lowest priority:", seo_weak$Keyword, "\n")

# Fit the click curve to NexStyle's own data rather than borrowing a benchmark.
# A log-log model is the standard functional form for position-to-CTR decay.
ctr_model <- lm(log(CTR) ~ log(Position), data = seo)
ctr_elasticity <- coef(ctr_model)[2]
ctr_r2 <- summary(ctr_model)$r.squared
predict_ctr <- function(pos) as.numeric(exp(predict(ctr_model, data.frame(Position = pos))))
cat("\nFitted click curve  log(CTR) = ", round(coef(ctr_model)[1], 3), " + ",
    round(ctr_elasticity, 3), " x log(Position)",
    "\n  R-squared ", round(ctr_r2, 3),
    ", p ", format.pval(summary(ctr_model)$coefficients[2, 4], digits = 3),
    "\n  Elasticity of ", round(ctr_elasticity, 2),
    " means roughly halving the position number nearly doubles the click-through rate.",
    "\n  Predicted CTR at position 3: ", round(predict_ctr(3), 2), "%",
    " | at position 5: ", round(predict_ctr(5), 2), "%\n", sep = "")

fig_seo <- ggplot(seo, aes(Position, CTR)) +
  stat_function(fun = function(x) exp(coef(ctr_model)[1]) * x^ctr_elasticity,
                colour = brand[["rose"]], linewidth = 0.9, linetype = "dashed") +
  geom_point(aes(size = Impressions, colour = Revenue), alpha = 0.9) +
  geom_text(data = seo %>% filter(Impressions > 55000 | Revenue > 30000),
            aes(label = Keyword), size = 2.6, vjust = -1.5, colour = brand[["navy"]]) +
  scale_colour_gradient(low = brand[["grey"]], high = brand[["navy"]],
                        labels = dollar_format(), name = NULL) +
  scale_size_continuous(range = c(2, 10), guide = "none") +
  scale_x_reverse(breaks = seq(2, 12, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Figure 8. NexStyle's own click curve",
       subtitle = paste0("Fitted power curve, R-squared ", round(ctr_r2, 2),
                         ". Bubble size is impressions, colour is revenue. Position axis reversed so rank 1 is on the right"),
       x = "Average search position", y = "Click-through rate",
       caption = "Dashed line is the fitted log-log model used to project the upside in Part 5. Source: NexStyle_SEO.csv") +
  theme_nexstyle()
save_fig(fig_seo, "fig08_seo_click_curve.png", height = 5.4)


## ---------------------------------------------------------------------------
## PART 5. FINDING SEO OPPORTUNITIES  (Position > 5)
## ---------------------------------------------------------------------------

rule("PART 5  SEO OPPORTUNITY KEYWORDS (POSITION > 5)")

TARGET_POSITION <- 3

seo_opportunities <- seo %>% filter(Position > 5) %>% arrange(desc(Impressions))
print(as.data.frame(seo_opportunities %>%
        select(Keyword, Impressions, Position, Clicks, CTR, Conversions,
               Conversion_Rate, Revenue, Revenue_per_Click) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

# Upside is projected from the fitted click curve at a realistic target rank,
# not from a flat portfolio average applied uniformly to every keyword. A
# feasibility discount penalises keywords that must climb further.
seo_upside <- seo_opportunities %>%
  mutate(
    Target_Position = TARGET_POSITION,
    Target_CTR      = predict_ctr(TARGET_POSITION),
    Positions_To_Climb = Position - TARGET_POSITION,
    Feasibility     = round(1 / (1 + Positions_To_Climb / 6), 2),
    Projected_Clicks = Impressions * Target_CTR / 100,
    Additional_Clicks = Projected_Clicks - Clicks,
    Projected_Revenue = Projected_Clicks * Revenue_per_Click,
    Revenue_Upside    = Projected_Revenue - Revenue,
    Expected_Upside   = Revenue_Upside * Feasibility,
    Priority_Rank     = rank(-Expected_Upside)) %>%
  arrange(desc(Expected_Upside))

cat("\nUpside of reaching position ", TARGET_POSITION,
    " (CTR ", round(predict_ctr(TARGET_POSITION), 2),
    "% from the fitted curve), with a feasibility\ndiscount for the distance each keyword must climb:\n", sep = "")
print(as.data.frame(seo_upside %>%
        select(Keyword, Impressions, Position, CTR, Clicks, Additional_Clicks,
               Revenue, Projected_Revenue, Revenue_Upside, Feasibility, Expected_Upside) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)
cat("\nGross modelled upside: $", format(round(sum(seo_upside$Revenue_Upside)), big.mark = ","),
    "\nFeasibility-adjusted upside: $", format(round(sum(seo_upside$Expected_Upside)), big.mark = ","),
    "\nThese are planning estimates on the SEO file's own scale and cannot be added",
    "\nto figures from the journey or SEM files.\n", sep = "")

fig_seo_opp <- ggplot(seo_upside %>% slice_head(n = 10),
                      aes(reorder(Keyword, Expected_Upside), Expected_Upside)) +
  geom_col(aes(y = Revenue_Upside), fill = brand[["sand"]], width = 0.65) +
  geom_col(fill = brand[["amber"]], width = 0.65) +
  geom_text(aes(label = paste0("$", format(round(Expected_Upside), big.mark = ","))),
            hjust = -0.12, size = 3, colour = brand[["navy"]]) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(), expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Figure 9. Feasibility-adjusted SEO revenue upside",
       subtitle = paste0("Solid bar is the expected value after discounting for how far each keyword must climb to reach position ",
                         TARGET_POSITION, ". Pale bar is the undiscounted projection"),
       x = NULL, y = "Additional revenue (modelled)",
       caption = "Assumes revenue per click is unchanged as ranking improves. Source: NexStyle_SEO.csv") +
  theme_nexstyle()
save_fig(fig_seo_opp, "fig09_seo_upside.png", height = 5.2)


## ---------------------------------------------------------------------------
## PART 6. SEM CAMPAIGN PERFORMANCE
## ---------------------------------------------------------------------------

rule("PART 6  SEM CAMPAIGN PERFORMANCE")

# Return on ad spend is a revenue ratio and cannot on its own say whether a
# campaign is profitable. Break-even ROAS is the reciprocal of gross margin.
BREAK_EVEN_ROAS <- 1 / GROSS_MARGIN
ROAS_INCREASE   <- 2 * BREAK_EVEN_ROAS   # roughly double break-even
ROAS_REDUCE     <- BREAK_EVEN_ROAS       # below break-even the campaign loses money

margin_scenarios <- data.frame(Gross_Margin = c(0.35, 0.45, 0.55, 0.65)) %>%
  mutate(Break_Even_ROAS = 1 / Gross_Margin,
         Campaigns_Losing_Money = sapply(Break_Even_ROAS,
           function(b) sum(sem_raw$Revenue / sem_raw$Cost < b)))
cat("Break-even ROAS depends entirely on gross margin:\n")
print(margin_scenarios %>% mutate(across(where(is.numeric), ~round(., 2))), row.names = FALSE)
cat("\nThis analysis assumes a ", GROSS_MARGIN * 100,
    "% gross margin, giving a break-even ROAS of ",
    round(BREAK_EVEN_ROAS, 2), "x.\n", sep = "")

sem <- sem_raw %>%
  mutate(CTR = Clicks / Impressions * 100,
         CPC = Cost / Clicks,
         Conversion_Rate = Conversions / Clicks * 100,
         CPA = Cost / Conversions,
         ROAS = Revenue / Cost,
         Rev_per_Conv = Revenue / Conversions,
         Gross_Profit = Revenue * GROSS_MARGIN,
         Contribution = Revenue * GROSS_MARGIN - Cost,
         Profitable = Contribution > 0,
         Decision = case_when(ROAS >= ROAS_INCREASE ~ "Increase investment",
                              ROAS <  ROAS_REDUCE   ~ "Reduce investment",
                              TRUE                  ~ "Maintain / monitor")) %>%
  mutate(Decision = factor(Decision, levels = c("Increase investment",
                                                "Maintain / monitor",
                                                "Reduce investment")))

cat("\nRanked by contribution profit after media cost:\n")
print(as.data.frame(sem %>% arrange(desc(Contribution)) %>%
        select(Campaign, Cost, Revenue, CTR, CPC, Conversion_Rate, CPA, ROAS,
               Contribution, Profitable, Decision) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

sem_totals <- sem %>% summarise(
  Campaigns = n(), Cost = sum(Cost), Revenue = sum(Revenue),
  Conversions = sum(Conversions), Contribution = sum(Contribution),
  Blended_CTR = sum(Clicks)/sum(Impressions)*100, Blended_CPC = sum(Cost)/sum(Clicks),
  Blended_CPA = sum(Cost)/sum(Conversions), Blended_ROAS = sum(Revenue)/sum(Cost))
cat("\nAccount totals:\n"); print(round(sem_totals, 2), row.names = FALSE)

cat("\nCampaigns losing money at a ", GROSS_MARGIN * 100, "% margin: ",
    paste(sem$Campaign[!sem$Profitable], collapse = ", "),
    "\nCombined contribution loss: $",
    format(round(abs(sum(sem$Contribution[!sem$Profitable]))), big.mark = ","), "\n", sep = "")

cat("\nBy decision group:\n")
print(as.data.frame(sem %>% group_by(Decision) %>%
        summarise(Campaigns = n(), Cost = sum(Cost), Revenue = sum(Revenue),
                  Conversions = sum(Conversions), Contribution = sum(Contribution),
                  Group_ROAS = sum(Revenue)/sum(Cost),
                  Group_CPA = sum(Cost)/sum(Conversions)) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

fig_sem <- ggplot(sem, aes(reorder(Campaign, ROAS), ROAS, fill = Decision)) +
  geom_col(width = 0.68) +
  geom_hline(yintercept = BREAK_EVEN_ROAS, colour = brand[["rose"]], linewidth = 0.8) +
  geom_hline(yintercept = sem_totals$Blended_ROAS, linetype = "dashed",
             colour = brand[["navy"]]) +
  geom_text(aes(label = paste0(round(ROAS, 2), "x   ",
                               ifelse(Contribution >= 0, "+$", "-$"),
                               format(round(abs(Contribution)), big.mark = ","))),
            hjust = -0.08, size = 2.9, colour = brand[["navy"]]) +
  annotate("text", x = 1.6, y = BREAK_EVEN_ROAS, hjust = -0.05, vjust = -0.6,
           label = paste0("break-even ", round(BREAK_EVEN_ROAS, 2), "x at ",
                          GROSS_MARGIN * 100, "% margin"),
           size = 3, colour = brand[["rose"]], fontface = "bold") +
  annotate("text", x = 4.2, y = sem_totals$Blended_ROAS, hjust = -0.05, vjust = -0.6,
           label = paste0("account average ", round(sem_totals$Blended_ROAS, 2), "x"),
           size = 3, colour = brand[["navy"]]) +
  coord_flip() +
  scale_fill_manual(values = c("Increase investment" = brand[["green"]],
                               "Maintain / monitor" = brand[["amber"]],
                               "Reduce investment" = brand[["rose"]])) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.28))) +
  labs(title = "Figure 10. Return on ad spend against the break-even line",
       subtitle = "Labels show ROAS and contribution profit after media cost. Two campaigns are below break-even and are destroying value",
       x = NULL, y = "ROAS (revenue per dollar of cost)",
       caption = "Source: NexStyle_SEM.csv. Contribution assumes a 45% gross margin.") +
  theme_nexstyle()
save_fig(fig_sem, "fig10_sem_roas.png", height = 5.6)


## ---------------------------------------------------------------------------
## PART 7. THE CTR TRAP
## ---------------------------------------------------------------------------

rule("PART 7  THE CTR TRAP")

sem_by_ctr <- sem %>% arrange(desc(CTR)) %>%
  mutate(CTR_Rank = row_number(),
         ROAS_Rank = rank(-ROAS, ties.method = "min"),
         CPA_Rank = rank(CPA, ties.method = "min"),
         Rank_Gap = ROAS_Rank - CTR_Rank)
print(as.data.frame(sem_by_ctr %>%
        select(Campaign, CTR, CTR_Rank, Conversion_Rate, CPC, CPA, CPA_Rank,
               ROAS, ROAS_Rank, Rank_Gap, Contribution, Decision) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

trap <- sem_by_ctr %>% filter(CTR_Rank <= 3) %>% arrange(desc(Rank_Gap)) %>% slice(1)
cat("\nCTR TRAP CAMPAIGN:", trap$Campaign, "\n")
cat("  CTR             :", round(trap$CTR, 2), "% (rank", trap$CTR_Rank, "of", nrow(sem), ")\n")
cat("  Conversion rate :", round(trap$Conversion_Rate, 2), "% versus a campaign average of",
    round(mean(sem$Conversion_Rate), 2), "%\n")
cat("  CPA             : $", round(trap$CPA, 2), " versus account $",
    round(sem_totals$Blended_CPA, 2), "\n", sep = "")
cat("  ROAS            :", round(trap$ROAS, 2), "x (rank", trap$ROAS_Rank, "of", nrow(sem),
    ") against break-even", round(BREAK_EVEN_ROAS, 2), "x\n")
cat("  Contribution    : $", format(round(trap$Contribution), big.mark = ","),
    " at a ", GROSS_MARGIN * 100, "% margin. The campaign does not merely underperform,",
    "\n                    it loses money.\n", sep = "")
cat("  Cost            : $", format(trap$Cost, big.mark = ","), " which is ",
    round(trap$Cost / sem_totals$Cost * 100, 1), "% of budget for ",
    round(trap$Revenue / sem_totals$Revenue * 100, 1), "% of paid revenue\n", sep = "")

fig_trap <- ggplot(sem, aes(CTR, ROAS)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = BREAK_EVEN_ROAS,
           fill = brand[["rose"]], alpha = 0.10) +
  geom_hline(yintercept = BREAK_EVEN_ROAS, colour = brand[["rose"]], linewidth = 0.7) +
  geom_point(aes(size = Cost, colour = Decision), alpha = 0.9) +
  geom_text(aes(label = Campaign), size = 2.7, vjust = -1.6, colour = brand[["navy"]]) +
  annotate("text", x = 4.15, y = 0.35, hjust = 0,
           label = "below break-even: every extra dollar spent destroys value",
           size = 3, colour = brand[["rose"]], fontface = "bold") +
  scale_colour_manual(values = c("Increase investment" = brand[["green"]],
                                 "Maintain / monitor" = brand[["amber"]],
                                 "Reduce investment" = brand[["rose"]])) +
  scale_size_continuous(range = c(3, 11), guide = "none") +
  scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(4, 12)) +
  scale_y_continuous(limits = c(0, 11)) +
  labs(title = "Figure 11. High click-through rate does not mean high return",
       subtitle = paste0("Bubble size is campaign cost. ", trap$Campaign, " ranks ",
                         trap$CTR_Rank, " of ", nrow(sem), " on CTR and last on ROAS, inside the loss-making zone"),
       x = "Click-through rate", y = "ROAS",
       caption = "Source: NexStyle_SEM.csv") +
  theme_nexstyle()
save_fig(fig_trap, "fig11_ctr_trap.png", height = 5.4)


## ---------------------------------------------------------------------------
## PART 8. ALLOCATING THE ADDITIONAL $20,000 SEM BUDGET
## ---------------------------------------------------------------------------

rule("PART 8  $20,000 INCREMENTAL SEM BUDGET ALLOCATION")

NEW_BUDGET  <- 20000
SCALE_CAP   <- 1.00
DIMINISHING <- 0.70

allocate_budget <- function(pool, budget, cap_mult, efficiency) {
  pool <- pool %>% mutate(Cap = Cost * cap_mult, Allocation = 0)
  remaining <- budget
  for (i in 1:100) {
    open <- pool$Allocation < pool$Cap - 1e-6
    if (!any(open) || remaining < 1e-6) break
    w <- pool$Contribution * open
    add <- remaining * w / sum(w)
    new_alloc <- pmin(pool$Allocation + add, pool$Cap)
    remaining <- remaining - sum(new_alloc - pool$Allocation)
    pool$Allocation <- new_alloc
  }
  pool %>% mutate(Share_of_Budget = Allocation / budget * 100,
                  New_Total_Spend = Cost + Allocation,
                  Expected_Revenue = Allocation * ROAS * efficiency,
                  Expected_Contribution = Expected_Revenue * GROSS_MARGIN - Allocation,
                  Expected_Conversions = Allocation / CPA * efficiency)
}

# Weighted by contribution profit, so the split follows money kept rather than
# money billed. Capped so no campaign more than doubles its spend.
budget_plan <- allocate_budget(sem %>% filter(Decision == "Increase investment"),
                               NEW_BUDGET, SCALE_CAP, DIMINISHING) %>%
  arrange(desc(Allocation))
print(as.data.frame(budget_plan %>%
        select(Campaign, ROAS, CPA, Conversion_Rate, Cost, Allocation, Share_of_Budget,
               New_Total_Spend, Expected_Revenue, Expected_Conversions,
               Expected_Contribution) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

cat("\nTotal allocated: $", format(round(sum(budget_plan$Allocation)), big.mark = ","),
    "\nExpected incremental revenue at ", DIMINISHING * 100, "% efficiency: $",
    format(round(sum(budget_plan$Expected_Revenue)), big.mark = ","),
    "\nExpected incremental contribution after margin and media cost: $",
    format(round(sum(budget_plan$Expected_Contribution)), big.mark = ","),
    "\nExpected incremental conversions: ", round(sum(budget_plan$Expected_Conversions)),
    "\nBlended incremental ROAS: ",
    round(sum(budget_plan$Expected_Revenue)/sum(budget_plan$Allocation), 2), "x\n", sep = "")

# The 70% efficiency figure is a judgement, so its influence is tested openly.
budget_sensitivity <- bind_rows(lapply(c(0.5, 0.6, 0.7, 0.8, 0.9, 1.0), function(e) {
  bp <- allocate_budget(sem %>% filter(Decision == "Increase investment"),
                        NEW_BUDGET, SCALE_CAP, e)
  data.frame(Efficiency = e * 100,
             Expected_Revenue = sum(bp$Expected_Revenue),
             Incremental_ROAS = sum(bp$Expected_Revenue) / NEW_BUDGET,
             Expected_Contribution = sum(bp$Expected_Contribution),
             Still_Profitable = sum(bp$Expected_Contribution) > 0)
}))
cat("\nSensitivity of the plan to the diminishing-returns assumption:\n")
print(budget_sensitivity %>% mutate(across(where(is.numeric), ~round(., 2))), row.names = FALSE)
cat("\nThe recommendation holds across the whole range tested, so the conclusion",
    "\ndoes not depend on the particular efficiency figure chosen.\n")

reallocation <- sem %>% filter(Decision == "Reduce investment") %>%
  mutate(Suggested_Cut_Pct = ifelse(!Profitable, 50, 30),
         Suggested_Cut = Cost * Suggested_Cut_Pct / 100,
         Revenue_Foregone = Suggested_Cut * ROAS,
         Contribution_Foregone = Revenue_Foregone * GROSS_MARGIN - Suggested_Cut,
         Revenue_If_Redeployed = Suggested_Cut *
           weighted.mean(budget_plan$ROAS, budget_plan$Allocation) * DIMINISHING,
         Contribution_If_Redeployed = Revenue_If_Redeployed * GROSS_MARGIN - Suggested_Cut,
         Net_Contribution_Gain = Contribution_If_Redeployed - Contribution_Foregone) %>%
  arrange(ROAS)
cat("\nRecommended reductions in the weak campaigns:\n")
print(as.data.frame(reallocation %>%
        select(Campaign, Cost, ROAS, CPA, Conversion_Rate, Contribution,
               Suggested_Cut_Pct, Suggested_Cut, Contribution_Foregone,
               Contribution_If_Redeployed, Net_Contribution_Gain) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)
cat("\nCash released: $", format(round(sum(reallocation$Suggested_Cut)), big.mark = ","),
    " | net contribution gain from redeploying it: $",
    format(round(sum(reallocation$Net_Contribution_Gain)), big.mark = ","), "\n", sep = "")

fig_budget <- ggplot(budget_plan, aes(reorder(Campaign, Allocation), Allocation)) +
  geom_col(fill = brand[["teal"]], width = 0.65) +
  geom_text(aes(label = paste0("$", format(round(Allocation), big.mark = ","),
                               "  (", round(Share_of_Budget), "%)")),
            hjust = -0.08, size = 3.1, colour = brand[["navy"]]) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(), expand = expansion(mult = c(0, 0.25))) +
  labs(title = "Figure 12. Recommended split of the additional $20,000 SEM budget",
       subtitle = "Weighted by contribution profit, capped so no campaign more than doubles its spend",
       x = NULL, y = "Incremental budget",
       caption = "Source: NexStyle_SEM.csv") +
  theme_nexstyle()
save_fig(fig_budget, "fig12_budget_allocation.png", height = 4.6)


## ---------------------------------------------------------------------------
## PART 9. OVERALL MARKETING DIAGNOSIS
## ---------------------------------------------------------------------------

rule("PART 9  OVERALL MARKETING DIAGNOSIS")

f <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ",")
mobile_gain_rev <- (mobile_fixed - mob$Purchases) * aov_overall

diagnosis <- data.frame(
  Area = c("Customer Journey", "Device Experience", "Marketing Channels",
           "Customer Retention", "SEO", "SEM"),
  Main_Finding = c(
    paste0("The journey leaks most heavily between product view and add to cart, where ",
           funnel_tbl$Customers_Lost[3], " of ", funnel_tbl$Customers[2],
           " interested browsers disappear. Both devices leak equally here, so this is a product-page problem, not a platform one."),
    paste0("Mobile is the majority of traffic and matches desktop until the cart, then collapses. This is the single largest recoverable loss in the dataset and the aggregate funnel hides it."),
    paste0("Email is the only channel whose advantage survives adjustment for visitor mix. Social buys volume that does not convert. The middle of the table cannot be ranked on this sample."),
    paste0("Returning visitors convert at a completely different level from new visitors and are the strongest predictor of purchase in the adjusted model."),
    paste0("Revenue is concentrated in a few well-ranked keywords while high-demand terms sit outside the click zone. NexStyle's own click curve is steep, so ranking gains convert directly into traffic."),
    paste0("Paid search is profitable in aggregate but two campaigns fall below break-even once gross margin is applied, and they hold a large share of the budget.")),
  Metric_Evidence = c(
    paste0("Product view to cart ", f(funnel_rates$ProductView_to_Cart_Rate),
           "% (95% CI ", f(prog_ci$lower[2]), " to ", f(prog_ci$upper[2]),
           "); a +5pp lift is worth $", f(stage_uplift$Extra_Revenue[1], 0),
           " per 500 sessions. Desktop and mobile differ by only ",
           f(abs(device_tests$Gap[2])), "pp here (p = ", f(device_tests$P_Value[2], 2), ")."),
    paste0("Mobile is ", f(mob$Traffic_Share), "% of traffic and converts ",
           f(mob$Conversion_Rate), "% against desktop ", f(des$Conversion_Rate),
           "%. Cart to checkout ", f(mob$Checkout_Rate), "% vs ", f(des$Checkout_Rate),
           "% (p = ", f(device_tests$P_Value[3], 3), "); checkout to purchase ",
           f(mob$Purchase_Rate), "% vs ", f(des$Purchase_Rate), "% (p = ",
           f(device_tests$P_Value[4], 3), "). Closing the gap is worth $",
           f(mobile_gain_rev, 0), " per 500 sessions."),
    paste0("Email $", f(channel_perf$Revenue_per_Visitor[channel_perf$Channel=="Email"], 2),
           " per visitor, adjusted odds ratio ",
           f(adj_effects$Odds_Ratio[adj_effects$Term=="Channel: Email"], 2),
           " (p = ", f(adj_effects$P_Value[adj_effects$Term=="Channel: Email"], 3),
           "). Social takes ", f(channel_perf$Traffic_Share[channel_perf$Channel=="Social"]),
           "% of traffic for ", f(channel_perf$Revenue_Share[channel_perf$Channel=="Social"]),
           "% of revenue. Overall channel effect p = ",
           format.pval(chan_chisq$p.value, digits = 2), "."),
    paste0("Returning conversion ", f(ret$Conversion_Rate), "% versus new ",
           f(new$Conversion_Rate), "% (difference ",
           f(ret$Conversion_Rate - new$Conversion_Rate), "pp, p < 0.001); adjusted odds ratio ",
           f(adj_effects$Odds_Ratio[adj_effects$Term=="Customer type: Returning"], 2),
           ". Revenue per customer $", f(ret$Revenue_per_Customer, 2), " versus $",
           f(new$Revenue_per_Customer, 2), "."),
    paste0(nrow(seo_opportunities), " of ", nrow(seo),
           " keywords rank beyond position 5, holding ",
           f(sum(seo_opportunities$Impressions)/sum(seo$Impressions)*100),
           "% of impressions but only ",
           f(sum(seo_opportunities$Clicks)/sum(seo$Clicks)*100),
           "% of clicks. Fitted click elasticity ", f(ctr_elasticity, 2),
           ", R-squared ", f(ctr_r2, 2), ". Feasibility-adjusted upside $",
           f(sum(seo_upside$Expected_Upside), 0), " on the SEO file's own scale."),
    paste0("Account ROAS ", f(sem_totals$Blended_ROAS, 2), "x against a break-even of ",
           f(BREAK_EVEN_ROAS, 2), "x at ", GROSS_MARGIN*100, "% margin. ",
           sum(!sem$Profitable), " campaigns are loss-making, together costing $",
           f(sum(sem$Cost[!sem$Profitable]), 0), " (",
           f(sum(sem$Cost[!sem$Profitable])/sem_totals$Cost*100),
           "% of budget) and destroying $",
           f(abs(sum(sem$Contribution[!sem$Profitable])), 0), " of contribution.")),
  Recommended_Action = c(
    "Attack the product page for all devices: sizing and fit guidance, clearer returns policy, total delivered cost shown early, richer imagery. Validate causes with session recordings and exit surveys before building.",
    "Run a mobile checkout audit as the first priority: number of form fields, guest checkout, digital wallet support, page speed, error handling and delivery-cost disclosure. This is a conversion-rate optimisation project, not a media spend decision.",
    "Grow Email and keep Organic. Hold Paid Search and Direct. Audit Social creative, landing pages and campaign objective before any further spend, and measure it on assisted conversions rather than last click.",
    "Build a structured retention programme: post-purchase and browse-abandonment email flows, account creation with saved sizing, and a loyalty scheme. Track repeat purchase rate within 90 days as the primary measure.",
    "Prioritise the high-impression, low-rank keywords using the feasibility-adjusted ranking rather than raw upside, and defend the keywords already ranking in the top three.",
    "Cut the two loss-making campaigns by half, hold the mid-table campaigns, and move the released cash plus the new budget into brand, remarketing and the high-intent product campaigns.")
)

for (i in seq_len(nrow(diagnosis))) {
  cat("\n", diagnosis$Area[i], "\n", strrep("-", nchar(diagnosis$Area[i])), "\n", sep = "")
  cat("Finding : ", diagnosis$Main_Finding[i], "\n", sep = "")
  cat("Evidence: ", diagnosis$Metric_Evidence[i], "\n", sep = "")
  cat("Action  : ", diagnosis$Recommended_Action[i], "\n", sep = "")
}

# Rank the opportunities on a common basis: revenue per 500 sessions, so that
# only journey-file figures are compared with each other.
opportunity_rank <- data.frame(
  Opportunity = c("Fix mobile checkout to desktop standard",
                  "Improve product view to cart by 5 points (all devices)",
                  "Improve cart to checkout by 5 points (all devices)",
                  "Shift traffic mix to 50% returning visitors"),
  Revenue_per_500_Sessions = c(mobile_gain_rev, stage_uplift$Extra_Revenue[1],
                               stage_uplift$Extra_Revenue[2],
                               mix_shift$Uplift_vs_Today[mix_shift$Returning_Share == 50]),
  Evidence_Strength = c("Strong: two significant hand-off gaps",
                        "Strong: largest observed loss",
                        "Moderate: second largest loss",
                        "Indicative: observational, self-selected group")) %>%
  mutate(Percent_of_Observed_Revenue = Revenue_per_500_Sessions / sum(journey$Revenue) * 100) %>%
  arrange(desc(Revenue_per_500_Sessions))
cat("\nOpportunities ranked on a single common basis (journey file only):\n")
print(opportunity_rank %>% mutate(across(where(is.numeric), ~round(., 1))), row.names = FALSE)

fig_opp <- ggplot(opportunity_rank,
                  aes(reorder(Opportunity, Revenue_per_500_Sessions),
                      Revenue_per_500_Sessions)) +
  geom_col(fill = brand[["navy"]], width = 0.6) +
  geom_text(aes(label = paste0("$", format(round(Revenue_per_500_Sessions), big.mark = ","),
                               "  (+", round(Percent_of_Observed_Revenue), "%)")),
            hjust = -0.08, size = 3.1, colour = brand[["navy"]]) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(), expand = expansion(mult = c(0, 0.3))) +
  labs(title = "Figure 13. Opportunities sized on a single common basis",
       subtitle = "Additional revenue per 500 sessions, with the percentage increase on observed revenue. Journey file only, so the bars are comparable",
       x = NULL, y = "Additional revenue per 500 sessions",
       caption = "Scenario models holding all other rates constant. Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle()
save_fig(fig_opp, "fig13_opportunity_ranking.png", height = 4.4)


## ---------------------------------------------------------------------------
## PARTS 10 TO 12. FUTURE MARKETING TECHNOLOGY CASES
## ---------------------------------------------------------------------------

rule("PARTS 10-12  FUTURE MARKETING TECHNOLOGY CASES")

tech_cases <- data.frame(
  Technology = c("AI shopping chatbot", "AR / VR virtual try-on",
                 "Advanced and quantum optimisation"),
  Problem_From_Data = c(
    paste0("Only ", f(funnel_rates$ProductView_to_Cart_Rate),
           "% of product viewers add to cart, and mobile loses a further ",
           f(des$Checkout_Rate - mob$Checkout_Rate),
           "pp at the cart and ", f(des$Purchase_Rate - mob$Purchase_Rate),
           "pp at checkout relative to desktop. New customers convert at ",
           f(new$Conversion_Rate), "% against ", f(ret$Conversion_Rate),
           "% for returning, which is consistent with unanswered questions blocking a ready decision."),
    paste0(funnel_tbl$Customers_Lost[3], " of ", funnel_tbl$Customers[2],
           " product viewers leave without adding to cart, and the loss is the same on desktop and mobile (p = ",
           f(device_tests$P_Value[2], 2),
           "), which points to the product proposition rather than the interface."),
    paste0("Budget is already misallocated at small scale: ROAS spans ",
           f(min(sem$ROAS), 2), "x to ", f(max(sem$ROAS), 2), "x across ", nrow(sem),
           " campaigns, ", sum(!sem$Profitable), " of which are below break-even.")),
  Intervention = c(
    "Proactive assistant on product, cart and checkout pages handling sizing, comparisons, stock, total delivered cost and returns policy, with human handover for complex cases.",
    "Camera-based try-on for footwear, sunglasses and accessories first, then garment fit visualisation from saved body measurements.",
    "Portfolio optimiser solving budget, bid, price and promotion allocation jointly across customers, products, keywords, channels and markets."),
  Expected_Behaviour = c(
    "Fewer abandoned product pages, faster decisions, fewer pre-purchase support drop-offs, particularly among new customers.",
    "Higher confidence in fit, more items added to cart, larger baskets and fewer size-driven returns.",
    "Budget reallocated continuously toward the highest marginal contribution rather than by periodic manual review."),
  Primary_KPI = c(
    "Product view to add-to-cart rate; cart to checkout rate; assisted conversion rate; contact deflection",
    "Add-to-cart rate; average order value; return rate; conversion rate",
    "Marginal contribution per dollar of spend; blended ROAS against break-even")
)
for (i in seq_len(nrow(tech_cases))) {
  cat("\n", tech_cases$Technology[i], "\n", strrep("-", nchar(tech_cases$Technology[i])), "\n", sep = "")
  cat("Problem from data -> ", tech_cases$Problem_From_Data[i], "\n", sep = "")
  cat("Action            -> ", tech_cases$Intervention[i], "\n", sep = "")
  cat("Expected behaviour-> ", tech_cases$Expected_Behaviour[i], "\n", sep = "")
  cat("KPI               -> ", tech_cases$Primary_KPI[i], "\n", sep = "")
}

scale_dims <- c(Customers = 1e7, Products = 1e5, Keywords = 5e4, Campaigns = 5e3,
                Prices = 20, Promotions = 15, Channels = 5, Countries = 8)
cat("\nPart 12 scale illustration. At the 2035 scale described in the brief the",
    "\nnumber of customer x product x price x promotion x keyword x channel x country",
    "\ncombinations is of the order 10^", round(sum(log10(scale_dims)), 1), ".\n", sep = "")
print(data.frame(Dimension = names(scale_dims),
                 Size = format(scale_dims, big.mark = ",", scientific = FALSE)),
      row.names = FALSE)

## A/B test sizing, with the trade-off between effect size and sample made explicit.
ab_size <- function(p1, mde, alpha = 0.05, power = 0.80) {
  p2 <- min(p1 + mde, 0.999); pbar <- (p1 + p2) / 2
  ceiling((qnorm(1 - alpha/2) * sqrt(2 * pbar * (1 - pbar)) +
           qnorm(power) * sqrt(p1*(1-p1) + p2*(1-p2)))^2 / mde^2)
}
p_base <- funnel_rates$ProductView_to_Cart_Rate / 100
n_per_arm <- ab_size(p_base, 0.05)

ab_plan <- data.frame(MDE_pp = c(2, 3, 5, 8, 10)) %>%
  mutate(Target_Rate = (p_base + MDE_pp/100) * 100,
         Per_Arm = sapply(MDE_pp/100, function(m) ab_size(p_base, m)),
         Total_Product_Viewers = Per_Arm * 2,
         Sessions_Required = round(Total_Product_Viewers /
           (funnel_counts$Product_Views / funnel_counts$Visitors), -2))
cat("\nChatbot A/B test sizing. Baseline add-to-cart rate ", f(p_base * 100),
    "%, 95% confidence, 80% power:\n", sep = "")
print(ab_plan %>% mutate(across(where(is.numeric), ~round(., 1))), row.names = FALSE)
cat("\nSmaller effects are worth detecting but cost sample. A 5-point target needs ",
    format(n_per_arm * 2, big.mark = ","), " product viewers;\ndetecting 2 points needs ",
    format(ab_plan$Total_Product_Viewers[1], big.mark = ","),
    ". NexStyle should fix the minimum effect worth acting on\nbefore the test starts, not after seeing the result.\n", sep = "")


## ---------------------------------------------------------------------------
## PART 13. NEXSTYLE 2035 FUTURE TECHNOLOGY BUDGET
## ---------------------------------------------------------------------------

rule("PART 13  $1,000,000 FUTURE TECHNOLOGY ALLOCATION")

future_budget <- data.frame(
  Technology = c("AI Chatbot", "AR / VR", "Advanced / Quantum Analytics"),
  Investment = c(450000, 350000, 200000),
  Problem_Identified_From_Data = c(
    paste0("Cart, checkout and purchase hand-offs lose ", sum(funnel_tbl$Customers_Lost[3:5]),
           " of ", funnel_tbl$Customers[2], " engaged browsers; the losses are concentrated on mobile, which is ",
           f(mob$Traffic_Share), "% of traffic; new customers convert at ",
           f(new$Conversion_Rate), "%."),
    paste0("Product view to cart is the largest single leak at ",
           f(funnel_tbl$Drop_Off_Rate[3]), "% drop-off (", funnel_tbl$Customers_Lost[3],
           " customers) and is identical across devices, so it is a fit and confidence problem."),
    paste0("Return on spend varies ", f(min(sem$ROAS), 2), "x to ", f(max(sem$ROAS), 2),
           "x with ", sum(!sem$Profitable), " campaigns below break-even, and $",
           f(sum(seo_upside$Expected_Upside), 0), " of organic value sits unclaimed.")),
  Expected_Benefit = c(
    "Improvement across three consecutive funnel stages, strongest where the mobile losses are, plus lower support cost.",
    "Higher add-to-cart rate and average order value in fit-sensitive categories, with lower return rates.",
    "Continuous reallocation of budget, bids and promotions as the catalogue and market scale."),
  KPI = c("Add-to-cart rate; cart-to-checkout rate by device; assisted conversion rate",
          "Add-to-cart rate; average order value; return rate; try-on to purchase ratio",
          "Marginal contribution per dollar; blended ROAS against break-even")
) %>% mutate(Share = Investment / sum(Investment) * 100)

print(future_budget %>% select(Technology, Investment, Share) %>%
        mutate(Investment = paste0("$", format(Investment, big.mark = ",", scientific = FALSE)),
               Share = paste0(round(Share), "%")), row.names = FALSE)
cat("\nTOTAL: $", format(sum(future_budget$Investment), big.mark = ",", scientific = FALSE),
    "\n", sep = "")
cat("\nLargest investment:", future_budget$Technology[which.max(future_budget$Investment)],
    "\nRationale: it is the only one of the three that acts on all three late-funnel",
    "\nhand-offs, it covers the whole catalogue from launch, and it is the fastest to",
    "\ntest cleanly. It also reaches the mobile checkout losses that the device",
    "\nanalysis identified as the largest recoverable amount in the dataset.\n")

fig_future <- ggplot(future_budget, aes(reorder(Technology, Investment), Investment)) +
  geom_col(fill = brand[["navy"]], width = 0.6) +
  geom_text(aes(label = paste0("$", format(Investment, big.mark = ",", scientific = FALSE),
                               "  (", round(Share), "%)")),
            hjust = -0.08, size = 3.3, colour = brand[["navy"]]) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(), expand = expansion(mult = c(0, 0.3))) +
  labs(title = "Figure 14. NexStyle 2035 future technology budget",
       subtitle = "Allocation follows the size of the funnel problem each technology addresses",
       x = NULL, y = "Investment",
       caption = "Hypothetical $1,000,000 budget as set out in the activity brief.") +
  theme_nexstyle()
save_fig(fig_future, "fig14_future_budget.png", height = 3.8)


## ---------------------------------------------------------------------------
## EXPORT RESULTS
## ---------------------------------------------------------------------------

rule("EXPORTING RESULTS")

write.csv(funnel_tbl,   file.path(OUT_DIR, "part1_funnel.csv"), row.names = FALSE)
write.csv(device_funnel,file.path(OUT_DIR, "part1b_device_funnel.csv"), row.names = FALSE)
write.csv(channel_perf, file.path(OUT_DIR, "part2_channels.csv"), row.names = FALSE)
write.csv(adj_effects,  file.path(OUT_DIR, "part2b_adjusted_effects.csv"), row.names = FALSE)
write.csv(customer_type_perf, file.path(OUT_DIR, "part3_customer_type.csv"), row.names = FALSE)
write.csv(seo,          file.path(OUT_DIR, "part4_seo_metrics.csv"), row.names = FALSE)
write.csv(seo_upside,   file.path(OUT_DIR, "part5_seo_opportunities.csv"), row.names = FALSE)
write.csv(sem,          file.path(OUT_DIR, "part6_sem_metrics.csv"), row.names = FALSE)
write.csv(budget_plan,  file.path(OUT_DIR, "part8_budget_plan.csv"), row.names = FALSE)
write.csv(diagnosis,    file.path(OUT_DIR, "part9_diagnosis.csv"), row.names = FALSE)

results <- list(
  data_quality = data_quality, scale_check = scale_check,
  paid_ratio = paid_ratio, organic_ratio = organic_ratio, journey = journey,
  funnel_counts = funnel_counts, funnel_rates = funnel_rates, funnel_tbl = funnel_tbl,
  prog_ci = prog_ci, stage_uplift = stage_uplift, worst_stage = worst_stage,
  aov_overall = aov_overall,
  device_funnel = device_funnel, device_tests = device_tests, mobile_gap = mobile_gap,
  mobile_fixed = mobile_fixed, mobile_gain_rev = mobile_gain_rev, des = des, mob = mob,
  channel_perf = channel_perf, channel_ci = channel_ci, chan_chisq = chan_chisq,
  adj_effects = adj_effects, model_adj = model_adj,
  mcfadden = 1 - model_adj$deviance / model_adj$null.deviance,
  lrt_p = lrt$`Pr(>Chi)`[2],
  customer_type_perf = customer_type_perf, retention_gap = retention_gap,
  ct_test = ct_test, mix_shift = mix_shift, new = new, ret = ret,
  seo = seo, seo_totals = seo_totals, ctr_by_band = ctr_by_band,
  seo_star = seo_star, seo_weak = seo_weak,
  seo_opportunities = seo_opportunities, seo_upside = seo_upside,
  ctr_model = ctr_model, ctr_elasticity = ctr_elasticity, ctr_r2 = ctr_r2,
  target_position = TARGET_POSITION, target_ctr = predict_ctr(TARGET_POSITION),
  sem = sem, sem_totals = sem_totals, sem_by_ctr = sem_by_ctr, trap = trap,
  gross_margin = GROSS_MARGIN, break_even_roas = BREAK_EVEN_ROAS,
  margin_scenarios = margin_scenarios,
  budget_plan = budget_plan, budget_sensitivity = budget_sensitivity,
  reallocation = reallocation, new_budget = NEW_BUDGET, diminishing = DIMINISHING,
  roas_increase = ROAS_INCREASE, roas_reduce = ROAS_REDUCE,
  diagnosis = diagnosis, opportunity_rank = opportunity_rank,
  tech_cases = tech_cases, future_budget = future_budget,
  n_per_arm = n_per_arm, ab_plan = ab_plan,
  generated = Sys.time()
)
saveRDS(results, file.path(PROJECT_DIR, "nexstyle_results.rds"))

cat("Figures written to:", FIG_DIR, "\n")
cat("CSV tables written to:", OUT_DIR, "\n")
rule("ANALYSIS COMPLETE")
