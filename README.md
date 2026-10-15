# NexStyle Marketing Analytics (R)

End-to-end marketing analysis for a fictional retailer, **NexStyle**, covering the full funnel: customer journey, paid channels (SEM), and organic search (SEO).

## What it does
- **Customer-journey funnel** analysis, including a device-level breakdown
- **Channel effectiveness** and adjusted channel effects
- **SEO** metrics and keyword/opportunity identification
- **SEM** performance metrics
- A recommended **budget-allocation plan** and overall diagnosis

All stages export tidy result tables to `output/` (funnel, channels, customer type, SEO metrics/opportunities, SEM metrics, budget plan, diagnosis).

## Repo layout
| Path | What it is |
|------|-----------|
| `NexStyle_Marketing_Analytics.R` | Main analysis script |
| `NexStyle_Marketing_Report.Rmd` | R Markdown report source |
| `NexStyle_Marketing_Analytics_Report.pdf` | Rendered report |
| `NexStyle_Customer_Journey.csv`, `NexStyle_SEO.csv`, `NexStyle_SEM.csv` | Input data |
| `output/` | Generated result tables |

## Reproduce
```r
# from the project folder
source("NexStyle_Marketing_Analytics.R")
rmarkdown::render("NexStyle_Marketing_Report.Rmd")
```

## Tech
R · tidyverse · R Markdown

*DAMO-520 Marketing Analytics (Week 9 activity), Master of Data Analytics.*
