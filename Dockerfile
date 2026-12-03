# Dockerfile for the ST558 final project NBA shot prediction API

# Base image with R and plumber already installed
FROM rstudio/plumber

# System libraries commonly needed to install R packages
RUN apt-get update -qq && apt-get install -y libssl-dev libcurl4-gnutls-dev libpng-dev

# R packages that api.R uses (ranger is needed to predict from the random forest)
RUN R -e "install.packages(c('dplyr', 'recipes', 'parsnip', 'workflows', 'ranger', 'bundle'))"

# Work in /app so the relative paths in api.R (data/..., model/...) resolve
WORKDIR /app

# Copy in the API file, the data (for default values and category levels),
# and the saved final model
COPY api.R api.R
COPY data/nba_shots.rds data/nba_shots.rds
COPY model/final_model.rds model/final_model.rds

# The API listens on port 8000
EXPOSE 8000

# Start the API, listening on all interfaces so it can be reached from outside the container
ENTRYPOINT ["R", "-e", "pr <- plumber::plumb('api.R'); pr$run(host = '0.0.0.0', port = 8000)"]
