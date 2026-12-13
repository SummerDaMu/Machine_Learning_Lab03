library(knitr)

latex_results <- kable(
  output_table,
  format = "latex",
  booktabs = TRUE,
  digits = 3,
  col.names = c(
    "Data",
    "Manual_k",
    "Pre_Result"
    ),
  caption = "Comparison of Manual_K and Output for the First 10 Points",
  label = "tab:COMPARISON RESULT"
)

writeLines(latex_results, "k_predict")
