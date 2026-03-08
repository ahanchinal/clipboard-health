# Clipboard Health — Shift Offers Analysis

Product analytics case study for Clipboard Health's marketplace — analyzing 266K+ shift offers across 132 workplaces to identify why workers take too long to view and claim shifts, and what drives conversion.

## Problem Statement

**How can workplaces reduce the create-to-view time for new offers shown to workers?**

Exploratory data analysis revealed that offers were viewed an average of 3.11 days after creation, with ~18% of shifts deleted after being viewed — suggesting a mismatch between when offers are posted and when workers are actively looking.

## Dataset Summary

| Metric | Value |
|--------|-------|
| Total workplaces | 132 |
| Total shift offers | 266,340 |
| Total workers | 10,291 |
| Unique shifts created | 19,900 |
| Shifts claimed | 13,064 (65.6%) |
| Shifts deleted | 3,668 (18.4%) |
| Shifts cancelled | 321 (1.6%) |

## Approach

### 1. Exploratory Data Analysis

Analyzed shifts by duration, starting hour, slot (AM/PM/NOC), and workplace. Key finding: workplaces with high viewership don't necessarily have high claim rates — and vice versa.

### 2. Quadrant Framework

Plotted workplaces on Views/Created Ratio vs. Claimed/Created % and segmented into four quadrants:

| Quadrant | Profile | Count |
|----------|---------|-------|
| Q1 | High Views, High Claims | Top performers |
| Q2 | Low Views, High Claims | 52 workplaces |
| Q3 | Low Views, Low Claims | Low performers |
| Q4 | High Views, Low Claims | 52 workplaces |

Focused comparative analysis on Q2 (successful despite low visibility) and Q4 (struggling despite high visibility).

### 3. Root Cause Analysis

Extracted per-workplace metrics — pay rates, shift timing, creation hours, view-to-claim times, slot distribution — and compared the best-of-best (Q2) against worst-of-worst (Q4):

| Metric | Q2 (Low Views, High Claims) | Q4 (High Views, Low Claims) |
|--------|----------------------------|----------------------------|
| Avg create-to-view time | 1.44 hours | 30.19 hours |
| Avg view-to-claim time | 26.6 seconds | 53.2 seconds |
| Avg pay rate | $33.06 | $23.51 |
| Avg shift start hour | 11:47 AM | 3:34 PM |
| Most common slot | Even (AM/PM/NOC) | Mostly PM |

## Key Findings

- **Pay rate is the strongest signal.** Q2 workplaces pay $33.06/hr avg vs. Q4's $23.51/hr — workers claim higher-paying offers nearly instantly (26.6s vs 53.2s).
- **Shift start time matters.** Workers prefer shifts starting around noon (11:47 AM). Q4 workplaces post shifts starting at 3:34 PM on average.
- **Creation timing creates a visibility gap.** Peak worker viewing happens at 12:00–14:00 hrs. Q4 workplaces create shifts at 13:00–15:00 and 17:00–19:00 — partially overlapping but often too late.
- **Create-to-view time is 20x higher for underperformers.** Q4 offers sit for 30+ hours before being viewed, compared to 1.4 hours in Q2.
- **Duration is not a differentiator.** Both quadrants target 8-hour shifts, which are the most claimed overall.

## Next Steps (Proposed)

- Map the full worker journey from notification to claim to identify UX bottlenecks
- Investigate whether workplace reputation or travel distance affects claim rates
- Test whether shifting creation times to align with peak viewing windows improves conversion
- Analyze whether Clipboard Health's pricing model incentivizes off-peak posting

## Files

- [`AdityaHanchinal_ClipboardHealthAssessment.pdf`](AdityaHanchinal_ClipboardHealthAssessment.pdf) — Full case study document with visualizations and heat maps
- [`AdityaHanchinal_ClipboardHealthAssessment.xlsx`](AdityaHanchinal_ClipboardHealthAssessment.xlsx) — EDA workbook with all data tables, quadrant analysis, and workplace summaries
- [`ClipboardHealth.R`](ClipboardHealth.R) — R scripts for shift time analysis, worker summaries, and visualization
- [`clipboard_queries.sql`](clipboard_queries.sql) — SQL queries for shift deletion and timing analysis

## Tools Used

- R (dplyr, lubridate, ggplot2, openxlsx)
- SQL
- Excel (pivot tables, scatter plots, heat maps)
