# 0_setup_environment.R
install.packages(c("tidyverse", "lubridate", "zoo", "shiny", "plotly", "DT"))
install.packages("keras3")

library(keras3)
keras3::install_keras()

cat("✅ Environment ready! TensorFlow + Keras3 installed.\n")
