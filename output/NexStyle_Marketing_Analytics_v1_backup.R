###############################################################################
# NexStyle Marketing Analytics Activity  |  Week 9
# Customer Journey | Channels | SEO | SEM | Future Marketing Technologies
#
# Author  : Israel Obokohwo  (NF1041893)
# Course  : Marketing Analytics
# Software: R with the dplyr / ggplot2 tidyverse stack
#
# PURPOSE
#   End-to-end marketing analytics workflow for NexStyle, a Canadian online
#   fashion and lifestyle retailer. The script answers Parts 1 to 13 of the
#   activity brief, produces the figures used in the written report, and
#   writes every result object to disk so the report and the analysis can
#   never drift apart.
#
# HOW TO RUN
#   1. Open this file in RStudio.
#   2. Adjust PROJECT_DIR below only if the folder is moved.
#   3. Source the whole file:  Ctrl + Shift + S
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

# A single visual identity for every figure in the report.
brand <- c(navy   = "#1F3B5B", teal = "#2E8B94", amber = "#D98B2B",
           rose   = "#B5485D", grey = "#8C949E", green = "#4C8C5A")

theme_nexstyle <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title      = element_text(face = "bold", size = base_size + 2,
                                     colour = brand[["navy"]]),
      plot.subtitle   = element_text(colour = brand[["grey"]], size = base_size - 1),
      plot.caption    = element_text(colour = brand[["grey"]], size = base_size - 2,
                                     hjust = 0),
      axis.title      = element_text(colour = brand[["navy"]], size = base_size - 1),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "bottom",
      legend.title    = element_blank()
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


## ---------------------------------------------------------------------------
## 1. DATA IMPORT AND QUALITY CHECK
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


## ---------------------------------------------------------------------------
## PART 1. CUSTOMER JOURNEY PERFORMANCE
## Visit -> Product View -> Add to Cart -> Checkout -> Purchase
## ---------------------------------------------------------------------------

rule("PART 1  CUSTOMER JOURNEY FUNNEL")

funnel_counts <- journey %>%
  summarise(
    Visitors      = n(),
    Product_Views = sum(Product_View),
    Add_to_Cart   = sum(Add_to_Cart),
    Checkout      = sum(Checkout),
    Purchases     = sum(Purchase)
  )
print(funnel_counts, row.names = FALSE)

funnel_rates <- funnel_counts %>%
  summarise(
    Visit_to_ProductView_Rate  = Product_Views / Visitors      * 100,
    ProductView_to_Cart_Rate   = Add_to_Cart   / Product_Views * 100,
    Cart_to_Checkout_Rate      = Checkout      / Add_to_Cart   * 100,
    Checkout_to_Purchase_Rate  = Purchases     / Checkout      * 100,
    Overall_Conversion_Rate    = Purchases     / Visitors      * 100
  )
cat("\nStage progression rates (%):\n")
print(round(funnel_rates, 2), row.names = FALSE)

# Tidy funnel table: how many customers are lost at each hand-off.
funnel_tbl <- data.frame(
  Stage = factor(c("Website Visit", "Product View", "Add to Cart",
                   "Checkout", "Purchase"),
                 levels = c("Website Visit", "Product View", "Add to Cart",
                            "Checkout", "Purchase")),
  Customers = as.numeric(unlist(funnel_counts))
) %>%
  mutate(
    Progression_Rate = c(NA, Customers[-1] / Customers[-length(Customers)] * 100),
    Customers_Lost   = c(NA, Customers[-length(Customers)] - Customers[-1]),
    Drop_Off_Rate    = 100 - Progression_Rate,
    Share_of_Visitors = Customers / max(Customers) * 100
  )
cat("\nFunnel with drop-off detail:\n")
print(funnel_tbl %>% mutate(across(where(is.numeric), ~round(., 2))),
      row.names = FALSE)

worst_stage_idx <- which.max(replace(funnel_tbl$Customers_Lost, 1, -Inf))
worst_stage <- paste(funnel_tbl$Stage[worst_stage_idx - 1], "to",
                     funnel_tbl$Stage[worst_stage_idx])
cat("\nLargest single loss of customers:", worst_stage,
    "|", funnel_tbl$Customers_Lost[worst_stage_idx], "customers",
    "(", round(funnel_tbl$Drop_Off_Rate[worst_stage_idx], 1), "% drop-off )\n")

# Sensitivity test: value of a 5 percentage point lift at each hand-off.
aov_overall <- sum(journey$Revenue) / sum(journey$Purchase)
base_rates  <- as.numeric(funnel_rates[1, 1:4]) / 100

stage_uplift <- do.call(rbind, lapply(seq_along(base_rates), function(i) {
  r <- base_rates
  r[i] <- min(r[i] + 0.05, 1)
  purch <- funnel_counts$Visitors * prod(r)
  data.frame(
    Hand_Off = c("Visit to Product View", "Product View to Add to Cart",
                 "Add to Cart to Checkout", "Checkout to Purchase")[i],
    Current_Rate = base_rates[i] * 100,
    Extra_Purchases = purch - funnel_counts$Purchases,
    Extra_Revenue   = (purch - funnel_counts$Purchases) * aov_overall
  )
})) %>% arrange(desc(Extra_Revenue))

cat("\nValue of a +5 percentage point improvement at each hand-off",
    "\n(per 500 sessions, average order value $", round(aov_overall, 2), "):\n", sep = "")
print(stage_uplift %>% mutate(across(where(is.numeric), ~round(., 2))),
      row.names = FALSE)

fig_funnel <- ggplot(funnel_tbl, aes(x = Stage, y = Customers)) +
  geom_col(fill = brand[["navy"]], width = 0.62) +
  geom_text(aes(label = Customers), vjust = -0.6, size = 3.9,
            colour = brand[["navy"]], fontface = "bold") +
  geom_text(aes(y = Customers / 2,
                label = ifelse(is.na(Progression_Rate), "",
                               paste0(round(Progression_Rate, 1), "% of\nprevious stage"))),
            colour = "white", size = 3.1) +
  scale_y_continuous(limits = c(0, 560), expand = c(0, 0)) +
  labs(title = "Figure 1. NexStyle customer journey funnel",
       subtitle = paste0("500 sessions. Overall conversion ",
                         round(funnel_rates$Overall_Conversion_Rate, 1),
                         "%. Largest loss: ", worst_stage, " (",
                         funnel_tbl$Customers_Lost[worst_stage_idx], " customers)"),
       x = NULL, y = "Customers reaching stage",
       caption = "Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle()
save_fig(fig_funnel, "fig01_funnel.png")


## ---------------------------------------------------------------------------
## PART 2. MARKETING CHANNEL PERFORMANCE
## ---------------------------------------------------------------------------

rule("PART 2  MARKETING CHANNEL PERFORMANCE")

channel_perf <- journey %>%
  group_by(Channel) %>%
  summarise(
    Visitors            = n(),
    Purchases           = sum(Purchase),
    Conversion_Rate     = sum(Purchase) / n() * 100,
    Total_Revenue       = sum(Revenue),
    Revenue_per_Visitor = sum(Revenue) / n(),
    Avg_Order_Value     = ifelse(sum(Purchase) > 0,
                                 sum(Revenue) / sum(Purchase), NA_real_),
    Cart_Rate           = sum(Add_to_Cart) / n() * 100,
    Avg_Satisfaction    = mean(Satisfaction),
    Returning_Share     = mean(Customer_Type == "Returning") * 100
  ) %>%
  ungroup() %>%
  mutate(Revenue_Share = Total_Revenue / sum(Total_Revenue) * 100,
         Traffic_Share = Visitors / sum(Visitors) * 100)

cat("Ranked by revenue per visitor (value density):\n")
print(as.data.frame(channel_perf %>% arrange(desc(Revenue_per_Visitor)) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

cat("\nRanked by total revenue (absolute contribution):\n")
print(as.data.frame(channel_perf %>% arrange(desc(Total_Revenue)) %>%
        select(Channel, Visitors, Purchases, Total_Revenue, Revenue_Share) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

best_channel  <- channel_perf$Channel[which.max(channel_perf$Revenue_per_Visitor)]
worst_channel <- channel_perf$Channel[which.min(channel_perf$Revenue_per_Visitor)]
cat("\nStrongest channel by revenue per visitor:", best_channel,
    "| Weakest:", worst_channel, "\n")

chan_long <- channel_perf %>%
  select(Channel, `Traffic share (%)` = Traffic_Share,
         `Revenue share (%)` = Revenue_Share) %>%
  pivot_longer(-Channel)

fig_channel_gap <- ggplot(chan_long,
                          aes(x = reorder(Channel, value), y = value, fill = name)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.65) +
  geom_text(aes(label = paste0(round(value, 1), "%")),
            position = position_dodge(width = 0.7), hjust = -0.15, size = 3.1) +
  coord_flip() +
  scale_fill_manual(values = c(brand[["grey"]], brand[["teal"]])) +
  scale_y_continuous(limits = c(0, 40), expand = c(0, 0)) +
  labs(title = "Figure 2. Traffic share versus revenue share by channel",
       subtitle = "Channels sitting below the traffic bar are attracting volume that does not convert",
       x = NULL, y = "Share of total (%)",
       caption = "Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle()
save_fig(fig_channel_gap, "fig02_channel_share.png")

fig_channel_rpv <- ggplot(channel_perf,
                          aes(x = Conversion_Rate, y = Revenue_per_Visitor)) +
  geom_point(aes(size = Visitors), colour = brand[["navy"]], alpha = 0.8) +
  geom_text(aes(label = Channel), vjust = -1.4, size = 3.4,
            colour = brand[["navy"]]) +
  scale_size_continuous(range = c(4, 12), guide = "none") +
  scale_y_continuous(labels = dollar_format(), limits = c(0, 66)) +
  scale_x_continuous(limits = c(5, 48), labels = function(x) paste0(x, "%")) +
  labs(title = "Figure 3. Channel quality map",
       subtitle = "Bubble size is visitor volume. Top right is high quality traffic",
       x = "Conversion rate", y = "Revenue per visitor",
       caption = "Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle()
save_fig(fig_channel_rpv, "fig03_channel_map.png", height = 5.4)


## ---------------------------------------------------------------------------
## PART 3. NEW VERSUS RETURNING CUSTOMERS
## ---------------------------------------------------------------------------

rule("PART 3  NEW VERSUS RETURNING CUSTOMERS")

customer_type_perf <- journey %>%
  group_by(Customer_Type) %>%
  summarise(
    Customers            = n(),
    Avg_Pages_Viewed     = mean(Pages_Viewed),
    Avg_Session_Minutes  = mean(Session_Minutes),
    Conversion_Rate      = sum(Purchase) / n() * 100,
    Revenue_per_Customer = sum(Revenue) / n(),
    Total_Revenue        = sum(Revenue),
    Avg_Order_Value      = ifelse(sum(Purchase) > 0,
                                  sum(Revenue) / sum(Purchase), NA_real_),
    Avg_Satisfaction     = mean(Satisfaction),
    Cart_Rate            = sum(Add_to_Cart) / n() * 100
  ) %>%
  ungroup() %>%
  mutate(Revenue_Share = Total_Revenue / sum(Total_Revenue) * 100,
         Customer_Share = Customers / sum(Customers) * 100)

print(as.data.frame(customer_type_perf %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

ret <- customer_type_perf %>% filter(Customer_Type == "Returning")
new <- customer_type_perf %>% filter(Customer_Type == "New")

retention_gap <- data.frame(
  Metric = c("Conversion rate", "Revenue per customer", "Pages viewed",
             "Session minutes", "Satisfaction score"),
  New       = c(new$Conversion_Rate, new$Revenue_per_Customer,
                new$Avg_Pages_Viewed, new$Avg_Session_Minutes, new$Avg_Satisfaction),
  Returning = c(ret$Conversion_Rate, ret$Revenue_per_Customer,
                ret$Avg_Pages_Viewed, ret$Avg_Session_Minutes, ret$Avg_Satisfaction)
) %>% mutate(Multiple = Returning / New)

cat("\nReturning customers relative to new customers:\n")
print(retention_gap %>% mutate(across(where(is.numeric), ~round(., 2))),
      row.names = FALSE)
cat("\nReturning visitors are", round(ret$Revenue_per_Customer /
      new$Revenue_per_Customer, 2), "times more valuable per session, while",
    "\nmaking up only", round(ret$Customer_Share, 1), "% of sessions and",
    round(ret$Revenue_Share, 1), "% of revenue.\n")

# What a 5 point shift in traffic mix toward returning visitors is worth.
mix_shift <- data.frame(Returning_Share = c(ret$Customer_Share,
                                            seq(45, 60, by = 5))) %>%
  mutate(
    Expected_Revenue = 500 * ((Returning_Share / 100) * ret$Revenue_per_Customer +
                              (1 - Returning_Share / 100) * new$Revenue_per_Customer),
    Uplift_vs_Today  = Expected_Revenue - sum(journey$Revenue),
    Uplift_Percent   = Uplift_vs_Today / sum(journey$Revenue) * 100
  )
cat("\nRevenue per 500 sessions at different returning-visitor mixes:\n")
print(mix_shift %>% mutate(across(where(is.numeric), ~round(., 2))), row.names = FALSE)

ct_long <- customer_type_perf %>%
  select(Customer_Type, `Conversion rate (%)` = Conversion_Rate,
         `Pages viewed` = Avg_Pages_Viewed,
         `Session minutes` = Avg_Session_Minutes,
         `Revenue per customer ($)` = Revenue_per_Customer) %>%
  pivot_longer(-Customer_Type)

fig_ct <- ggplot(ct_long, aes(x = Customer_Type, y = value, fill = Customer_Type)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = round(value, 1)), vjust = -0.5, size = 3.2,
            colour = brand[["navy"]]) +
  facet_wrap(~name, scales = "free_y", nrow = 1) +
  scale_fill_manual(values = c(New = brand[["grey"]], Returning = brand[["teal"]])) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Figure 4. New versus returning customer behaviour",
       subtitle = "Returning visitors browse longer, convert far more often, and spend more per session",
       x = NULL, y = NULL,
       caption = "Source: NexStyle_Customer_Journey.csv") +
  theme_nexstyle() + theme(legend.position = "none")
save_fig(fig_ct, "fig04_new_vs_returning.png", height = 4.3)


## ---------------------------------------------------------------------------
## PART 4. SEO PERFORMANCE
## ---------------------------------------------------------------------------

rule("PART 4  SEO KEYWORD PERFORMANCE")

seo <- seo_raw %>%
  mutate(
    CTR              = Clicks / Impressions * 100,
    Conversion_Rate  = Conversions / Clicks * 100,
    Revenue_per_Click = Revenue / Clicks,
    Revenue_per_1k_Impressions = Revenue / Impressions * 1000,
    Position_Band = cut(Position, breaks = c(0, 3, 5, 8, Inf),
                        labels = c("Positions 1-3", "Positions 4-5", "Positions 6-8", "Beyond position 8"))
  )

cat("All keywords, ranked by revenue:\n")
print(as.data.frame(seo %>% arrange(desc(Revenue)) %>%
        select(Keyword, Impressions, Clicks, Position, CTR, Conversions,
               Conversion_Rate, Revenue, Revenue_per_Click) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

seo_totals <- seo %>% summarise(
  Impressions = sum(Impressions), Clicks = sum(Clicks),
  Conversions = sum(Conversions), Revenue = sum(Revenue),
  Blended_CTR = sum(Clicks) / sum(Impressions) * 100,
  Blended_Conv_Rate = sum(Conversions) / sum(Clicks) * 100,
  Blended_RPC = sum(Revenue) / sum(Clicks))
cat("\nSEO portfolio totals:\n")
print(round(seo_totals, 2), row.names = FALSE)

ctr_by_band <- seo %>% group_by(Position_Band) %>%
  summarise(Keywords = n(), Avg_Position = mean(Position),
            Avg_CTR = mean(CTR), Avg_Conv_Rate = mean(Conversion_Rate),
            Avg_RPC = mean(Revenue_per_Click), Revenue = sum(Revenue))
cat("\nPerformance by search-position band (the SEO value curve):\n")
print(as.data.frame(ctr_by_band %>% mutate(across(where(is.numeric), ~round(., 2)))),
      row.names = FALSE)

seo_star  <- seo %>% arrange(desc(Revenue)) %>% slice(1)
seo_weak  <- seo %>% arrange(Revenue_per_1k_Impressions) %>% slice(1)
cat("\nStrongest performer:", seo_star$Keyword,
    "| Lowest priority:", seo_weak$Keyword, "\n")

fig_seo <- ggplot(seo, aes(x = Position, y = CTR)) +
  geom_smooth(method = "loess", se = FALSE, colour = brand[["grey"]],
              linetype = "dashed", linewidth = 0.7, span = 1) +
  geom_point(aes(size = Impressions, colour = Revenue), alpha = 0.9) +
  geom_text(data = seo %>% filter(Impressions > 55000 | Revenue > 30000),
            aes(label = Keyword), size = 2.7, vjust = -1.5,
            colour = brand[["navy"]]) +
  scale_colour_gradient(low = brand[["grey"]], high = brand[["navy"]],
                        labels = dollar_format()) +
  scale_size_continuous(range = c(2, 10), guide = "none") +
  scale_x_reverse(breaks = seq(2, 12, 2)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(title = "Figure 5. Click-through rate collapses as search position falls",
       subtitle = "Bubble size is impressions, colour is revenue. Position axis is reversed so rank 1 is on the right",
       x = "Average search position", y = "Click-through rate",
       caption = "Source: NexStyle_SEO.csv") +
  theme_nexstyle()
save_fig(fig_seo, "fig05_seo_position_ctr.png", height = 5.4)


## ---------------------------------------------------------------------------
## PART 5. FINDING SEO OPPORTUNITIES  (Position > 5)
## ---------------------------------------------------------------------------

rule("PART 5  SEO OPPORTUNITY KEYWORDS (POSITION > 5)")

seo_opportunities <- seo %>%
  filter(Position > 5) %>%
  arrange(desc(Impressions))

print(as.data.frame(seo_opportunities %>%
        select(Keyword, Impressions, Position, Clicks, CTR, Conversions,
               Conversion_Rate, Revenue, Revenue_per_Click) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

# Quantify the prize. If a keyword moved into the top-3 band it would be
# expected to earn roughly the click-through rate that band already achieves.
target_ctr <- seo %>% filter(Position <= 4) %>% summarise(m = mean(CTR)) %>% pull(m)

seo_upside <- seo_opportunities %>%
  mutate(
    Target_CTR         = target_ctr,
    Projected_Clicks   = Impressions * target_ctr / 100,
    Additional_Clicks  = Projected_Clicks - Clicks,
    Projected_Revenue  = Projected_Clicks * Revenue_per_Click,
    Revenue_Upside     = Projected_Revenue - Revenue
  ) %>%
  arrange(desc(Revenue_Upside))

cat("\nModelled upside of reaching a top-4 average position",
    "(target CTR", round(target_ctr, 2), "%, keyword's own revenue per click held constant):\n")
print(as.data.frame(seo_upside %>%
        select(Keyword, Impressions, Position, CTR, Clicks, Additional_Clicks,
               Revenue, Projected_Revenue, Revenue_Upside) %>%
        mutate(across(where(is.numeric), ~round(., 0)))), row.names = FALSE)
cat("\nTotal modelled SEO upside across all position>5 keywords: $",
    format(round(sum(seo_upside$Revenue_Upside)), big.mark = ","), "\n", sep = "")

fig_seo_opp <- ggplot(seo_upside %>% slice_head(n = 10),
                      aes(x = reorder(Keyword, Revenue_Upside), y = Revenue_Upside)) +
  geom_col(fill = brand[["amber"]], width = 0.65) +
  geom_text(aes(label = paste0("$", format(round(Revenue_Upside), big.mark = ","))),
            hjust = -0.1, size = 3.1, colour = brand[["navy"]]) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(),
                     expand = expansion(mult = c(0, 0.18))) +
  labs(title = "Figure 6. Modelled revenue upside from SEO ranking improvement",
       subtitle = paste0("Keywords currently ranked beyond position 5, if lifted to the top-4 average CTR of ",
                         round(target_ctr, 1), "%"),
       x = NULL, y = "Additional annual revenue (modelled)",
       caption = "Illustrative model. Assumes revenue per click is unchanged as ranking improves.") +
  theme_nexstyle()
save_fig(fig_seo_opp, "fig06_seo_upside.png", height = 5.2)


## ---------------------------------------------------------------------------
## PART 6. SEM CAMPAIGN PERFORMANCE
## ---------------------------------------------------------------------------

rule("PART 6  SEM CAMPAIGN PERFORMANCE")

ROAS_INCREASE <- 4.5   # comfortably above the blended account return
ROAS_REDUCE   <- 2.5   # below this the campaign dilutes account profitability

sem <- sem_raw %>%
  mutate(
    CTR             = Clicks / Impressions * 100,
    CPC             = Cost / Clicks,
    Conversion_Rate = Conversions / Clicks * 100,
    CPA             = Cost / Conversions,
    ROAS            = Revenue / Cost,
    Gross_Profit    = Revenue - Cost,
    Rev_per_Conv    = Revenue / Conversions,
    Decision = case_when(
      ROAS >= ROAS_INCREASE ~ "Increase investment",
      ROAS <  ROAS_REDUCE   ~ "Reduce investment",
      TRUE                  ~ "Maintain / monitor")
  ) %>%
  mutate(Decision = factor(Decision, levels = c("Increase investment",
                                                "Maintain / monitor",
                                                "Reduce investment")))

cat("Ranked by return on ad spend:\n")
print(as.data.frame(sem %>% arrange(desc(ROAS)) %>%
        select(Campaign, Impressions, Clicks, Cost, Conversions, Revenue,
               CTR, CPC, Conversion_Rate, CPA, ROAS, Decision) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

cat("\nRanked by cost per acquisition (efficiency of spend):\n")
print(as.data.frame(sem %>% arrange(CPA) %>%
        select(Campaign, Cost, Conversions, CPA, ROAS, Decision) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

sem_totals <- sem %>% summarise(
  Campaigns = n(), Cost = sum(Cost), Revenue = sum(Revenue),
  Conversions = sum(Conversions), Gross_Profit = sum(Revenue) - sum(Cost),
  Blended_CTR  = sum(Clicks) / sum(Impressions) * 100,
  Blended_CPC  = sum(Cost) / sum(Clicks),
  Blended_CPA  = sum(Cost) / sum(Conversions),
  Blended_ROAS = sum(Revenue) / sum(Cost))
cat("\nAccount totals:\n")
print(round(sem_totals, 2), row.names = FALSE)

cat("\nCampaigns by decision group:\n")
print(as.data.frame(sem %>% group_by(Decision) %>%
        summarise(Campaigns = n(), Cost = sum(Cost), Revenue = sum(Revenue),
                  Conversions = sum(Conversions),
                  Group_ROAS = sum(Revenue) / sum(Cost),
                  Group_CPA  = sum(Cost) / sum(Conversions)) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

fig_sem <- ggplot(sem, aes(x = reorder(Campaign, ROAS), y = ROAS, fill = Decision)) +
  geom_col(width = 0.68) +
  geom_hline(yintercept = sem_totals$Blended_ROAS, linetype = "dashed",
             colour = brand[["navy"]]) +
  geom_text(aes(label = paste0(round(ROAS, 2), "x")), hjust = -0.2, size = 3.1,
            colour = brand[["navy"]]) +
  annotate("text", x = 1.4, y = sem_totals$Blended_ROAS + 0.05,
           label = paste0("Account average ", round(sem_totals$Blended_ROAS, 2), "x"),
           hjust = 0, size = 3, colour = brand[["navy"]]) +
  coord_flip() +
  scale_fill_manual(values = c("Increase investment" = brand[["green"]],
                               "Maintain / monitor"  = brand[["amber"]],
                               "Reduce investment"   = brand[["rose"]])) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Figure 7. Return on ad spend by campaign",
       subtitle = "Every dollar of media cost returns this much revenue",
       x = NULL, y = "ROAS (revenue per dollar of cost)",
       caption = "Source: NexStyle_SEM.csv") +
  theme_nexstyle()
save_fig(fig_sem, "fig07_sem_roas.png", height = 5.4)


## ---------------------------------------------------------------------------
## PART 7. THE CTR TRAP
## ---------------------------------------------------------------------------

rule("PART 7  THE CTR TRAP")

sem_by_ctr <- sem %>%
  arrange(desc(CTR)) %>%
  mutate(CTR_Rank  = row_number(),
         ROAS_Rank = rank(-ROAS, ties.method = "min"),
         CPA_Rank  = rank(CPA,   ties.method = "min"),
         Rank_Gap  = ROAS_Rank - CTR_Rank)

print(as.data.frame(sem_by_ctr %>%
        select(Campaign, CTR, CTR_Rank, Conversion_Rate, CPC, CPA, CPA_Rank,
               ROAS, ROAS_Rank, Rank_Gap, Decision) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

# The trap campaign is the one whose CTR rank most flatters its true return.
trap <- sem_by_ctr %>% filter(CTR_Rank <= 3) %>% arrange(desc(Rank_Gap)) %>% slice(1)
cat("\nCTR TRAP CAMPAIGN:", trap$Campaign, "\n")
cat("  CTR             :", round(trap$CTR, 2), "% (rank", trap$CTR_Rank, "of", nrow(sem), ")\n")
cat("  Conversion rate :", round(trap$Conversion_Rate, 2), "% versus the campaign",
    "average of",
    round(mean(sem$Conversion_Rate), 2), "%\n")
cat("  CPA             : $", round(trap$CPA, 2), " versus account $",
    round(sem_totals$Blended_CPA, 2), "\n", sep = "")
cat("  ROAS            :", round(trap$ROAS, 2), "x (rank", trap$ROAS_Rank, "of", nrow(sem), ")\n")
cat("  Cost            : $", format(trap$Cost, big.mark = ","),
    " which is ", round(trap$Cost / sem_totals$Cost * 100, 1),
    "% of total paid-search budget for only ",
    round(trap$Revenue / sem_totals$Revenue * 100, 1), "% of paid revenue\n", sep = "")

fig_trap <- ggplot(sem, aes(x = CTR, y = ROAS)) +
  geom_hline(yintercept = sem_totals$Blended_ROAS, linetype = "dashed",
             colour = brand[["grey"]]) +
  geom_point(aes(size = Cost, colour = Decision), alpha = 0.9) +
  geom_text(aes(label = Campaign), size = 2.8, vjust = -1.5,
            colour = brand[["navy"]]) +
  scale_colour_manual(values = c("Increase investment" = brand[["green"]],
                                 "Maintain / monitor"  = brand[["amber"]],
                                 "Reduce investment"   = brand[["rose"]])) +
  scale_size_continuous(range = c(3, 11), guide = "none") +
  scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(4, 12)) +
  scale_y_continuous(limits = c(0, 11)) +
  labs(title = "Figure 8. High click-through rate does not mean high return",
       subtitle = paste0("Bubble size is campaign cost. ", trap$Campaign,
                         " ranks ", trap$CTR_Rank, " on CTR but ",
                         trap$ROAS_Rank, " on ROAS"),
       x = "Click-through rate", y = "ROAS",
       caption = "Source: NexStyle_SEM.csv") +
  theme_nexstyle()
save_fig(fig_trap, "fig08_ctr_trap.png", height = 5.4)


## ---------------------------------------------------------------------------
## PART 8. ALLOCATING THE ADDITIONAL $20,000 SEM BUDGET
## ---------------------------------------------------------------------------

rule("PART 8  $20,000 INCREMENTAL SEM BUDGET ALLOCATION")

NEW_BUDGET   <- 20000
SCALE_CAP    <- 1.00   # no campaign may more than double its current spend
DIMINISHING  <- 0.70   # incremental dollars assumed 70% as efficient as today

# Iterative capped allocation, weighted by current gross profit. Profit is used
# rather than raw ROAS so that scale and efficiency both influence the split.
alloc_pool <- sem %>% filter(Decision == "Increase investment") %>%
  mutate(Cap = Cost * SCALE_CAP, Allocation = 0)

remaining <- NEW_BUDGET
for (i in 1:50) {
  open <- alloc_pool$Allocation < alloc_pool$Cap - 1e-6
  if (!any(open) || remaining < 1e-6) break
  w <- alloc_pool$Gross_Profit * open
  add <- remaining * w / sum(w)
  new_alloc <- pmin(alloc_pool$Allocation + add, alloc_pool$Cap)
  remaining <- remaining - sum(new_alloc - alloc_pool$Allocation)
  alloc_pool$Allocation <- new_alloc
}

budget_plan <- alloc_pool %>%
  mutate(
    Share_of_Budget    = Allocation / NEW_BUDGET * 100,
    New_Total_Spend    = Cost + Allocation,
    Spend_Increase_Pct = Allocation / Cost * 100,
    Expected_Revenue   = Allocation * ROAS * DIMINISHING,
    Expected_Profit    = Expected_Revenue - Allocation,
    Expected_Conversions = Allocation / CPA * DIMINISHING
  ) %>%
  arrange(desc(Allocation))

print(as.data.frame(budget_plan %>%
        select(Campaign, ROAS, CPA, Conversion_Rate, Cost, Allocation,
               Share_of_Budget, New_Total_Spend, Expected_Revenue,
               Expected_Conversions, Expected_Profit) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)

cat("\nTotal allocated: $", format(round(sum(budget_plan$Allocation)), big.mark = ","),
    "\nExpected incremental revenue at ", DIMINISHING * 100,
    "% efficiency: $", format(round(sum(budget_plan$Expected_Revenue)), big.mark = ","),
    "\nExpected incremental conversions: ", round(sum(budget_plan$Expected_Conversions)),
    "\nBlended incremental ROAS: ",
    round(sum(budget_plan$Expected_Revenue) / sum(budget_plan$Allocation), 2), "x\n", sep = "")

# Separately, money that should be pulled out of the weak campaigns.
reallocation <- sem %>%
  filter(Decision == "Reduce investment") %>%
  mutate(Suggested_Cut_Pct = ifelse(ROAS < 2, 50, 30),
         Suggested_Cut = Cost * Suggested_Cut_Pct / 100,
         Revenue_Foregone = Suggested_Cut * ROAS,
         Revenue_If_Redeployed = Suggested_Cut *
                                 weighted.mean(budget_plan$ROAS, budget_plan$Allocation) *
                                 DIMINISHING,
         Net_Revenue_Gain = Revenue_If_Redeployed - Revenue_Foregone) %>%
  arrange(ROAS)

cat("\nRecommended reductions in the weak campaigns (separate from the new $20,000):\n")
print(as.data.frame(reallocation %>%
        select(Campaign, Cost, ROAS, CPA, Conversion_Rate,
               Suggested_Cut_Pct, Suggested_Cut, Revenue_Foregone,
               Revenue_If_Redeployed, Net_Revenue_Gain) %>%
        mutate(across(where(is.numeric), ~round(., 2)))), row.names = FALSE)
cat("\nCash released for redeployment: $",
    format(round(sum(reallocation$Suggested_Cut)), big.mark = ","), "\n", sep = "")

fig_budget <- ggplot(budget_plan,
                     aes(x = reorder(Campaign, Allocation), y = Allocation)) +
  geom_col(fill = brand[["teal"]], width = 0.65) +
  geom_text(aes(label = paste0("$", format(round(Allocation), big.mark = ","),
                               "  (", round(Share_of_Budget), "%)")),
            hjust = -0.08, size = 3.1, colour = brand[["navy"]]) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(),
                     expand = expansion(mult = c(0, 0.25))) +
  labs(title = "Figure 9. Recommended split of the additional $20,000 SEM budget",
       subtitle = "Weighted by current gross profit, capped so no campaign more than doubles its spend",
       x = NULL, y = "Incremental budget",
       caption = "Source: NexStyle_SEM.csv") +
  theme_nexstyle()
save_fig(fig_budget, "fig09_budget_allocation.png", height = 4.6)


## ---------------------------------------------------------------------------
## PART 9. OVERALL MARKETING DIAGNOSIS
## ---------------------------------------------------------------------------

rule("PART 9  OVERALL MARKETING DIAGNOSIS")

f <- function(x, d = 1) formatC(x, format = "f", digits = d, big.mark = ",")

diagnosis <- data.frame(
  Area = c("Customer Journey", "Marketing Channels", "Customer Retention",
           "SEO", "SEM"),
  Main_Finding = c(
    paste0("The journey leaks most heavily between product view and add to cart, ",
           "where ", funnel_tbl$Customers_Lost[3], " of ",
           funnel_tbl$Customers[2], " interested browsers disappear."),
    paste0("Email and Organic buy the most valuable traffic, while Social ",
           "delivers volume that does not convert."),
    paste0("Returning visitors convert at a completely different level from new ",
           "visitors, yet they are a minority of sessions."),
    paste0("Revenue is concentrated in a small group of top-3 ranked keywords, ",
           "while high-demand keywords sit outside the top 5 and earn very few clicks."),
    paste0("Paid search is profitable overall, but the spend is not distributed ",
           "in line with return.")),
  Metric_Evidence = c(
    paste0("Product view to cart rate ", f(funnel_rates$ProductView_to_Cart_Rate),
           "%; overall conversion ", f(funnel_rates$Overall_Conversion_Rate),
           "%; a +5pp lift here is worth $",
           f(stage_uplift$Extra_Revenue[1], 0), " per 500 sessions."),
    paste0("Email $", f(channel_perf$Revenue_per_Visitor[channel_perf$Channel == "Email"], 2),
           " revenue per visitor at ",
           f(channel_perf$Conversion_Rate[channel_perf$Channel == "Email"]),
           "% conversion, versus Social $",
           f(channel_perf$Revenue_per_Visitor[channel_perf$Channel == "Social"], 2),
           " at ", f(channel_perf$Conversion_Rate[channel_perf$Channel == "Social"]),
           "%. Social takes ",
           f(channel_perf$Traffic_Share[channel_perf$Channel == "Social"]),
           "% of traffic for ",
           f(channel_perf$Revenue_Share[channel_perf$Channel == "Social"]),
           "% of revenue."),
    paste0("Returning conversion ", f(ret$Conversion_Rate), "% versus new ",
           f(new$Conversion_Rate), "%; revenue per customer $",
           f(ret$Revenue_per_Customer, 2), " versus $", f(new$Revenue_per_Customer, 2),
           " (", f(ret$Revenue_per_Customer / new$Revenue_per_Customer, 1), "x)."),
    paste0(nrow(seo_opportunities), " of ", nrow(seo),
           " keywords rank beyond position 5 and hold ",
           f(sum(seo_opportunities$Impressions) / sum(seo$Impressions) * 100),
           "% of impressions but only ",
           f(sum(seo_opportunities$Clicks) / sum(seo$Clicks) * 100),
           "% of clicks. Modelled upside $",
           f(sum(seo_upside$Revenue_Upside), 0), "."),
    paste0("Account ROAS ", f(sem_totals$Blended_ROAS, 2), "x, but campaign ROAS ranges ",
           f(min(sem$ROAS), 2), "x to ", f(max(sem$ROAS), 2), "x and CPA ranges $",
           f(min(sem$CPA), 2), " to $", f(max(sem$CPA), 2), ".")),
  Recommended_Action = c(
    "Attack the product-page-to-cart step first: sizing guidance, fit and returns clarity, richer product imagery, and on-page assistance.",
    "Hold or grow Email and Organic, keep Paid Search steady, and audit Social creative, targeting and landing pages before spending more on it.",
    "Build a structured retention programme (post-purchase email flow, account creation incentive, loyalty scheme) to shift the traffic mix toward returning visitors.",
    "Prioritise the high-impression, low-rank keywords for content and technical SEO work rather than the keywords that already rank well.",
    "Move budget from the low-ROAS awareness and competitor campaigns into brand, remarketing and the high-intent product campaigns.")
)

for (i in seq_len(nrow(diagnosis))) {
  cat("\n", diagnosis$Area[i], "\n", strrep("-", nchar(diagnosis$Area[i])), "\n", sep = "")
  cat("Finding : ", diagnosis$Main_Finding[i], "\n", sep = "")
  cat("Evidence: ", diagnosis$Metric_Evidence[i], "\n", sep = "")
  cat("Action  : ", diagnosis$Recommended_Action[i], "\n", sep = "")
}


## ---------------------------------------------------------------------------
## PARTS 10 TO 12. FUTURE MARKETING TECHNOLOGY CASES
## ---------------------------------------------------------------------------

rule("PARTS 10-12  FUTURE MARKETING TECHNOLOGY CASES")

tech_cases <- data.frame(
  Technology = c("AI shopping chatbot", "AR / VR virtual try-on",
                 "Advanced and quantum optimisation"),
  Problem_From_Data = c(
    paste0("Only ", f(funnel_rates$ProductView_to_Cart_Rate),
           "% of product viewers add to cart and only ",
           f(funnel_rates$Cart_to_Checkout_Rate),
           "% of carts reach checkout, which points to unanswered questions about ",
           "sizing, fit, shipping and returns."),
    paste0(funnel_tbl$Customers_Lost[3], " of ", funnel_tbl$Customers[2],
           " product viewers leave without adding to cart, the single largest ",
           "loss in the funnel, and new customers convert at only ",
           f(new$Conversion_Rate), "%."),
    paste0("Budget is already misallocated at small scale: ROAS spans ",
           f(min(sem$ROAS), 2), "x to ", f(max(sem$ROAS), 2), "x across only ",
           nrow(sem), " campaigns and ", nrow(seo), " keywords.")),
  Intervention = c(
    "Proactive assistant on product and cart pages handling sizing, comparisons, stock, shipping and return policy, with human handover for complex cases.",
    "Camera-based try-on for footwear, sunglasses and accessories first, then garment fit visualisation using body measurements.",
    "Portfolio optimiser that solves budget, bid, price and promotion allocation jointly across customers, products, keywords, channels and markets."),
  Expected_Behaviour = c(
    "Fewer abandoned product pages, faster decisions, fewer pre-purchase support drop-offs.",
    "Higher confidence in fit, more items added to cart, larger baskets and fewer size-driven returns.",
    "Budget continuously reallocated toward the highest marginal return rather than by periodic manual review."),
  Primary_KPI = c(
    "Product view to add-to-cart rate, cart to checkout rate, chatbot-assisted conversion rate",
    "Add-to-cart rate, average order value, return rate, conversion rate",
    "Blended ROAS, marginal ROAS, contribution profit per dollar of spend")
)

for (i in seq_len(nrow(tech_cases))) {
  cat("\n", tech_cases$Technology[i], "\n",
      strrep("-", nchar(tech_cases$Technology[i])), "\n", sep = "")
  cat("Problem from data -> ", tech_cases$Problem_From_Data[i], "\n", sep = "")
  cat("Action            -> ", tech_cases$Intervention[i], "\n", sep = "")
  cat("Expected behaviour-> ", tech_cases$Expected_Behaviour[i], "\n", sep = "")
  cat("KPI               -> ", tech_cases$Primary_KPI[i], "\n", sep = "")
}

# Scale of the optimisation problem referenced in Part 12.
scale_dims <- c(Customers = 1e7, Products = 1e5, Keywords = 5e4,
                Campaigns = 5e3, Prices = 20, Promotions = 15,
                Channels = 5, Countries = 8)
cat("\nPart 12 scale illustration. Today's analysis covers",
    format(nrow(journey) * nrow(seo) * nrow(sem), big.mark = ","),
    "row-level combinations.\n")
cat("At the 2035 scale described in the brief, the number of customer x product x",
    "\nprice x promotion x keyword x channel combinations is of the order 10^",
    round(sum(log10(scale_dims)), 1), ".\n", sep = "")
print(data.frame(Dimension = names(scale_dims),
                 Size = format(scale_dims, big.mark = ",", scientific = FALSE)),
      row.names = FALSE)

# A/B test sizing for the chatbot pilot (Part 10 measurement plan).
p_base <- funnel_rates$ProductView_to_Cart_Rate / 100
mde    <- 0.05
p_alt  <- p_base + mde
n_per_arm <- ceiling((1.96 * sqrt(2 * mean(c(p_base, p_alt)) * (1 - mean(c(p_base, p_alt)))) +
                      0.84 * sqrt(p_base * (1 - p_base) + p_alt * (1 - p_alt)))^2 / mde^2)
cat("\nChatbot A/B test sizing. Baseline add-to-cart rate ", f(p_base * 100),
    "%, target ", f(p_alt * 100), "%.\n",
    "Required product viewers per arm at 95% confidence and 80% power: ",
    format(n_per_arm, big.mark = ","), " (", format(n_per_arm * 2, big.mark = ","),
    " in total).\n", sep = "")


## ---------------------------------------------------------------------------
## PART 13. NEXSTYLE 2035 FUTURE TECHNOLOGY BUDGET
## ---------------------------------------------------------------------------

rule("PART 13  $1,000,000 FUTURE TECHNOLOGY ALLOCATION")

future_budget <- data.frame(
  Technology = c("AI Chatbot", "AR / VR", "Advanced / Quantum Analytics"),
  Investment = c(450000, 350000, 200000),
  Problem_Identified_From_Data = c(
    paste0("Cart, checkout and purchase hand-offs lose ",
           sum(funnel_tbl$Customers_Lost[3:5]), " of ", funnel_tbl$Customers[2],
           " engaged browsers; new customers convert at only ",
           f(new$Conversion_Rate), "%."),
    paste0("Product view to cart is the single largest leak at ",
           f(funnel_tbl$Drop_Off_Rate[3]), "% drop-off (",
           funnel_tbl$Customers_Lost[3], " customers)."),
    paste0("Return on spend varies from ", f(min(sem$ROAS), 2), "x to ",
           f(max(sem$ROAS), 2), "x and $", f(sum(seo_upside$Revenue_Upside), 0),
           " of SEO value sits unclaimed.")),
  Expected_Benefit = c(
    "Improvement across three consecutive funnel stages, plus lower support cost and faster response times.",
    "Higher add-to-cart rate and average order value in fit-sensitive categories, with lower return rates.",
    "Continuous, automated reallocation of budget, bids and promotions as the catalogue and market scale."),
  KPI = c("Add-to-cart rate, cart-to-checkout rate, assisted conversion rate, contact deflection",
          "Add-to-cart rate, average order value, return rate, try-on engagement to purchase ratio",
          "Blended and marginal ROAS, contribution profit, forecast accuracy")
) %>%
  mutate(Share = Investment / sum(Investment) * 100)

print(future_budget %>% select(Technology, Investment, Share) %>%
        mutate(Investment = paste0("$", format(Investment, big.mark = ",")),
               Share = paste0(round(Share), "%")), row.names = FALSE)
cat("\nTOTAL: $", format(sum(future_budget$Investment), big.mark = ",",
                            scientific = FALSE), "\n", sep = "")
cat("\nLargest investment:", future_budget$Technology[which.max(future_budget$Investment)],
    "\nRationale: the chatbot is the only one of the three that acts on all three",
    "\nlate-funnel hand-offs at once, it can cover the entire catalogue from day one,",
    "\nand it is the fastest to test with a clean A/B design.\n")

fig_future <- ggplot(future_budget,
                     aes(x = reorder(Technology, Investment), y = Investment)) +
  geom_col(fill = brand[["navy"]], width = 0.6) +
  geom_text(aes(label = paste0("$", format(Investment, big.mark = ","),
                               "  (", round(Share), "%)")),
            hjust = -0.08, size = 3.3, colour = brand[["navy"]]) +
  coord_flip() +
  scale_y_continuous(labels = dollar_format(),
                     expand = expansion(mult = c(0, 0.3))) +
  labs(title = "Figure 10. NexStyle 2035 future technology budget",
       subtitle = "Allocation follows the size of the funnel problem each technology addresses",
       x = NULL, y = "Investment",
       caption = "Hypothetical $1,000,000 budget as set out in the activity brief.") +
  theme_nexstyle()
save_fig(fig_future, "fig10_future_budget.png", height = 3.8)


## ---------------------------------------------------------------------------
## EXPORT RESULTS
## ---------------------------------------------------------------------------

rule("EXPORTING RESULTS")

write.csv(funnel_tbl,        file.path(OUT_DIR, "part1_funnel.csv"), row.names = FALSE)
write.csv(channel_perf,      file.path(OUT_DIR, "part2_channels.csv"), row.names = FALSE)
write.csv(customer_type_perf,file.path(OUT_DIR, "part3_customer_type.csv"), row.names = FALSE)
write.csv(seo,               file.path(OUT_DIR, "part4_seo_metrics.csv"), row.names = FALSE)
write.csv(seo_upside,        file.path(OUT_DIR, "part5_seo_opportunities.csv"), row.names = FALSE)
write.csv(sem,               file.path(OUT_DIR, "part6_sem_metrics.csv"), row.names = FALSE)
write.csv(budget_plan,       file.path(OUT_DIR, "part8_budget_plan.csv"), row.names = FALSE)
write.csv(diagnosis,         file.path(OUT_DIR, "part9_diagnosis.csv"), row.names = FALSE)

results <- list(
  data_quality = data_quality, journey = journey,
  funnel_counts = funnel_counts, funnel_rates = funnel_rates,
  funnel_tbl = funnel_tbl, stage_uplift = stage_uplift,
  worst_stage = worst_stage, aov_overall = aov_overall,
  channel_perf = channel_perf, best_channel = best_channel,
  worst_channel = worst_channel,
  customer_type_perf = customer_type_perf, retention_gap = retention_gap,
  mix_shift = mix_shift, new = new, ret = ret,
  seo = seo, seo_totals = seo_totals, ctr_by_band = ctr_by_band,
  seo_opportunities = seo_opportunities, seo_upside = seo_upside,
  target_ctr = target_ctr,
  sem = sem, sem_totals = sem_totals, sem_by_ctr = sem_by_ctr, trap = trap,
  budget_plan = budget_plan, reallocation = reallocation,
  new_budget = NEW_BUDGET, diminishing = DIMINISHING,
  roas_increase = ROAS_INCREASE, roas_reduce = ROAS_REDUCE,
  diagnosis = diagnosis, tech_cases = tech_cases,
  future_budget = future_budget, n_per_arm = n_per_arm,
  generated = Sys.time()
)
saveRDS(results, file.path(PROJECT_DIR, "nexstyle_results.rds"))

cat("Figures written to:", FIG_DIR, "\n")
cat("CSV tables written to:", OUT_DIR, "\n")
cat("Result object written to:", file.path(PROJECT_DIR, "nexstyle_results.rds"), "\n")
rule("ANALYSIS COMPLETE")
