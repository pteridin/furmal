# A small targets pipeline to try furmal's pipeline view on:
#   furmal::furmal("inst/examples/pipeline")
#   furmal::furmal_review("inst/examples/pipeline")
library(targets)
library(tarchetypes)
tar_source()

# Defined here instead of in R/, so furmal does not record it: the pipeline
# view shows it as unrecorded code.
round_table <- function(x) round(x, 2)

list(
  tar_target(raw, data.frame(x = 1:20, y = 1:20 + sin(1:20))),
  tar_target(cleaned, clean_data(raw)),
  tar_map(
    values = list(method = c("lm", "glm")),
    tar_target(model, fit_model(cleaned, method))
  ),
  tar_target(table, round_table(summarise_models(list(model_lm, model_glm))))
)
