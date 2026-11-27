# `plot_likert()` Function Documentation

## Description

`plot_likert()` creates bar charts for Likert-scale data or other categorical responses. It uses the `ggplot2` package and provides various styling options including text placement, missing value handling, and reverse coding.

## Usage

```r
plot_likert(
  question,
  data = NULL,
  title = "",
  subtitle = NULL,
  bar_color = "steelblue",
  labels = NULL,
  caption_size = 10,
  caption_face = c("plain", "bold"),
  legend = c("off", "on", "caption"),
  xlab = "Response", ylab = "",
  na_plot = c("bar", "graph"),
  na_label = "Did not respond", valid_label = "Responded",
  text_position = c("none", "inside", "outside_colored"),
  reverse_coding = FALSE,
  reverse_text_order = TRUE,
  caption = NULL
)
```

## Arguments

| Parameter | Description | Default |
|-----------|-------------|---------|
| `question` | Formula indicating the response variable and data argument | Required |
| `data` | Data frame containing the data. If NULL, uses global environment | NULL |
| `title` | Plot title (optional) | "" |
| `subtitle` | Plot subtitle (optional) | NULL |
| `bar_color` | Single color or vector of colors for bars | "steelblue" |
| `labels` | Custom labels for response levels (reversed if reverse_coding=TRUE) | NULL (numeric 1:n) |
| `caption_size` | Font size for caption | 10 |
| `caption_face` | Font face for caption ("plain" or "bold") | "plain" |
| `legend` | Legend placement ("off", "on", or "caption") | "off" |
| `xlab` | X-axis label | "Response" |
| `ylab` | Y-axis label | "" (empty) |
| `na_plot` | How to display missing values: "bar" (dark bar at 0) or "graph" (pie chart with percentage) | "bar" |
| `na_label` | Label for NA category in graph style | "Did not respond" |
| `valid_label` | Label for valid responses in graph style | "Responded" |
| `text_position` | Where to place text: "none" (no labels), "inside" (labels inside bars), or "outside_colored" (colored legend) | "none" |
| `reverse_coding` | If TRUE, treats higher values as stronger agreement and plots left-to-right | FALSE |
| `reverse_text_order` | If TRUE and reverse_coding=TRUE, reverses text order in caption | TRUE |
| `caption` | Caption text (appears only if legend="caption") | NULL |

## Details

- **Text Positioning**: Controls where response labels appear. "inside" places them within bars; "outside_colored" creates a colored legend outside the plot.

- **Reverse Coding**: When TRUE, treats 5 as "Strongest Agreement" and 1 as "Weakest Agreement", reversing the default numeric order (which treats 1 as weakest). Use `reverse_text_order=TRUE` with this to match caption text to the reversed bar ordering.

- **Missing Values**: Two display options:
  - `"bar"`: Adds a dark bar at x=0 showing NA count and percentage
  - `"graph"`: Replaces bar at 0 with a pie chart showing NA vs valid response percentages

## Examples

```r
# Basic usage
library(crimeTools)
plot_likert(question = ~response, data = df, title = "Survey Results")

# With text inside bars
plot_likert(question = ~response, data = df, text_position = "inside")

# Custom colors and labels
plot_likert(question = ~response, data = df,
            bar_color = c("#2196F3", "#4CAF50", "#FFC107"),
            labels = c("Excellent", "Good", "Fair", "Poor"))

# Reverse-coded data (higher = stronger agreement)
plot_likert(question = ~response, data = df, reverse_coding = TRUE,
            caption = "Stronger Agreement ← Neutral ← Stronger Disagreement")
```

## Dependencies

- `ggplot2`
- `scales`
