# Require natureCount R client
# see https://birdscanada.github.io/naturecounts/index.html
install.packages(
  "naturecounts",
  repos = c(
    birdscanada = "https://birdscanada.r-universe.dev",
    CRAN = "https://cloud.r-project.org"
  )
)

library(naturecounts)
nc_count(username = "kcazelles")

rnest_results <- nc_query_table(table = "Rnest", username = "kcazelles")
rnest_results |> save(file = "data/rnest_results.rda")
