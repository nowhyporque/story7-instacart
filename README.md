# Data Story 7 — Instacart's Segments Aren't Real. Its Best Customers Are.

Kevin Velasquez · DATA 608, CUNY SPS, Fall 2026

A Shiny app that lets the reader test a claim instead of taking it on trust:
Instacart's customer segments are a decision rather than a discovery, while the
thing that actually predicts revenue — how often somebody orders — holds up
under every setting the app offers.

**Live app:** <paste your Posit Connect Cloud URL here once deployed>

---

## The argument, tab by tab

| Tab | Role in the arc |
|---|---|
| **Overview** | The lead. States the finding at the settings it was written for, with the headline numbers from all 206,209 customers. |
| **Segments** | The development. Three controls refit the model so you can watch the segments move, plus two checks showing no segment count is the right one. |
| **Value** | The second development. The pattern that does not depend on any of those choices, on two separate axes. |
| **Customers** | The fine detail. Every record behind the charts, searchable, sortable, downloadable. |
| **About** | Data, method, limitations, and what the app answers that a static figure could not. |

## The controls

Three of the five change what is **computed**, not just what is shown:

1. **Segment count** (2–8) — refits the clustering.
2. **Clustering method** — k-means or hierarchical Ward linkage.
3. **Basket measure** — share of the basket or raw item counts. This one is the
   argument in miniature: on raw counts the taste segments collapse into basket
   size tiers, because the first component tracks basket size at r = 0.972
   against r = 0.122 on shares.

Two filter who is shown: a minimum order count, and the department a customer's
top aisle belongs to.

Drill-down works two ways: hover any dot on the cluster map for that customer's
record, or use the Customers tab for the full table.

## Files

```
app.R                      the entire application
data/customers.csv         8,000 sampled customers: components, cluster
                           assignments for every method/measure/k, orders, items
data/cluster_labels.csv    segment names and population shares
data/aisle_shares.csv      per customer basket share for 46 aisles
data/diagnostics.csv       within-cluster spread and silhouette by k
data/frequency_deciles.csv full-data frequency groups
data/facts.csv             headline figures computed on all 206,209 customers
prep/build_app_data.py     one-time script that built everything in data/
```

Nothing in `data/` is hand-entered; all of it comes out of `prep/build_app_data.py`.

## Running it locally

```r
install.packages(c("shiny", "bslib", "ggplot2", "dplyr", "tidyr",
                   "scales", "plotly", "DT"))
shiny::runApp()          # from inside this folder
```

The app loads in about a second and needs no network access. The expensive work
(principal components, 28 k-means fits, two Ward linkages) was done once in the
prep step, so every control responds immediately.

## Getting the data

The app is self-contained — `data/` is included and is about 3 MB, so there is
nothing to download to run it.

To rebuild `data/` from scratch you need the course copies of the Instacart
Online Grocery Shopping Dataset 2017: `user_features.csv`, `orders.csv`,
`products.csv`, `aisles.csv` and `departments.csv`. Point the `UP` path at the
top of `prep/build_app_data.py` at the folder holding them and run:

```bash
pip install numpy pandas scipy scikit-learn
python prep/build_app_data.py
```

It takes roughly ten minutes and is seeded, so it reproduces the shipped files
exactly. The heavy fitting was done offline in Python precisely so the deployed
app never has to do it; the application itself is entirely R.

## Deploying to Posit Connect Cloud

**From RStudio (simplest).** Open `app.R`, click the Publish button, choose
Posit Connect Cloud, and confirm that `app.R` and the whole `data/` folder are
ticked in the file list. No dependency file is needed this way.

**From GitHub.** Connect Cloud needs a dependency file sitting next to `app.R`.
Generate it on your own machine, where your real package versions live:

```r
install.packages("rsconnect")
setwd("path/to/this/folder")
rsconnect::writeManifest()      # writes manifest.json
```

Commit `manifest.json` along with `app.R` and `data/`, push, then in Connect
Cloud choose **New content → GitHub**, pick the repo and branch, and set the
primary file to `app.R`.

One deliberate omission: no `manifest.json` ships in this zip. A manifest pins
exact package versions, and one generated anywhere other than your own machine
would pin versions that may not resolve for you. Generate it yourself with the
command above.

## Method notes

- Principal components on 134 standardised aisle columns, ten components kept
  for clustering, first two plotted. Both the share and raw count versions.
- k-means with 25 restarts, fitted on all 206,209 customers for k = 2…8.
  Hierarchical clustering uses Ward linkage on Euclidean distances, fitted on
  the 8,000 customer sample because the full distance matrix does not fit in
  memory.
- Charts and the record table use a fixed, seeded random sample of 8,000
  customers. Headline figures, segment percentages and frequency groups come
  from all 206,209.
- Silhouette widths are averaged over 5,000 customers. The dashed reference is
  the same score for five synthetic, genuinely separated blobs.
- The seven day-of-week columns are excluded: they are documented as order
  counts but sum exactly to each customer's item total and run about ten times
  their real order count, so they are items counted by day. Recency, the third
  leg of RFM, is not available because the data has no fixed reference date.
- Okabe-Ito for segments, with the palette's yellow darkened for contrast on
  white; viridis and a diverging orange-to-blue scale wherever colour stands
  for a number.
