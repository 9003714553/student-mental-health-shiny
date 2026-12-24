FROM rocker/shiny-verse:latest

# Install system dependencies for topicmodels and tm
USER root
RUN apt-get update && apt-get install -y --no-install-recommends \
    libgsl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

# Install remaining R packages using pak for fast binary installs
RUN R -e "install.packages('pak')"
RUN R -e "pak::pkg_install(c('bslib', 'tidytext', 'textdata', 'prophet', 'wordcloud', 'plotly', 'DT', 'topicmodels', 'tm', 'shinydashboard'))"

# Set up app directory
WORKDIR /app
COPY . /app

# Ensure correct permissions for the non-root user (1000) used by Hugging Face
RUN chown -R 1000:1000 /app

# Switch to non-root user
USER 1000

# Set HOME to the writable app directory for caching
ENV HOME=/app

# Pre-download sentiment lexicons so they are cached inside the container image
RUN R -e "ns <- asNamespace('utils'); unlockBinding('menu', ns); assign('menu', function(choices, graphics = FALSE, title = NULL) 1, envir = ns); options(textdata_confirm_license = TRUE); tidytext::get_sentiments('nrc'); tidytext::get_sentiments('bing')"

# Expose the Hugging Face Spaces port
EXPOSE 7860

# Run the app directly
CMD ["R", "-e", "shiny::runApp('/app', port=7860, host='0.0.0.0')"]
