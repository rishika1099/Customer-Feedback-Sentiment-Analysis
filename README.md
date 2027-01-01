# ReviewRadar

**Subject**  Programming for Data Science (R and Shiny)

**Concepts**  Text classification, multinomial Naive Bayes, decision trees and class balancing

Compare Naive Bayes and a decision tree, explore sentiment trends and identify recurring complaint terms.

**[Launch the interactive dashboard](https://rishika1099.github.io/Customer-Feedback-Sentiment-Analysis/)** · [Sample CSV](sample.csv) · [Shiny source](app/app.R)

![ReviewRadar with synthetic sample data](dashboard.png)

## Workflow and architecture

```mermaid
flowchart TD
    N0["Review CSV"] --> N1["Extract word counts"] --> N2["Naive Bayes predictions"] --> N3["Compare sentiment labels"] --> N4["Monthly trends and complaint terms"]
    N1 --> N5["Decision tree predictions"] --> N3
    N6["Synthetic training reviews"] --> N7["Optional class balancing"] --> N2
    N7 --> N5
```

## How R and Shiny work in this app

[app.R](app/app.R) defines the Shiny controls and the R calculations. For GitHub Pages, [build.R](build.R) exports the app with Shinylive. The browser loads webR to execute R locally. When an input changes, Shiny reruns the dashboard code and calls `analyze(data(),input)` with the current data and settings.

**Compare predictions for a review**

1. R splits the text into words and counts matches against the training vocabulary. Balancing repeats negative training examples when enabled.
2. R computes Naive Bayes scores from word frequencies. A separate function, `tree_score()`, uses counts of words specific to each class.
3. The table displays both labels. If a review contains no recognized words, `classify()` marks it as uncertain.

From [app.R](app/app.R#L144)

```r
d$tree <- classify(tr)
```

## Explore your data

Start with the built-in example, then choose **Upload CSV** to replace it. Use a UTF-8 file with a header, up to 5,000 rows and 1 MB. Download the filtered report with **Export CSV**. Reset restores the sample.

\`\`\`csv
date,review
\`\`\`

Use ISO dates such as 2026-01-31. A small, synthetic English corpus trains a smoothed multinomial Naive Bayes model and a shallow Gini tree using counts of class-specific words. Optional oversampling repeats minority examples. The table shows each prediction. The chart summarizes up to twelve recent months after filtering. Unfamiliar language, mixed opinions, sarcasm and negation can be misclassified. Agreement does not establish accuracy.

## Run and test

From the project root with R 4.3 or newer, install the packages and launch the app.

\`\`\`r
install.packages(c("shiny", "shinylive"))
shiny::runApp("app")
\`\`\`

Run \`Rscript test.R\` for model, input and reactive server checks. Run \`Rscript build.R\` to export the web app into \`site/\`. Publish the contents of that directory to the root of the \`gh-pages\` branch, including \`.nojekyll\`.

The GitHub Pages version uses [Shinylive](https://github.com/posit-dev/r-shinylive) and webR to run R in the browser. First load downloads the runtime. CSV analysis takes place on the device. Local Shiny sessions process data on the machine running R.

Created as an applied extension of Programming for Data Science coursework. All bundled examples are synthetic.
