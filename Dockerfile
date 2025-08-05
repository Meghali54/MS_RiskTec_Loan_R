FROM rocker/shiny

# Install any R packages your app needs
RUN R -e "install.packages(c('shiny', 'tidyverse', 'data.table', 'randomForest'), repos='https://cloud.r-project.org/')"

# Copy your app to the image
COPY . /srv/shiny-server/

# Set permissions
RUN chown -R shiny:shiny /srv/shiny-server

# Run the app
EXPOSE 3838
CMD ["/usr/bin/shiny-server"]
