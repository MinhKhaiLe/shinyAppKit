FROM rocker/shiny:latest

ENV APP_ENV=production
ENV RENV_CONFIG_REPOS_OVERRIDE=https://cloud.r-project.org

RUN install2.r --error renv remotes
RUN apt-get update && apt-get install -y --no-install-recommends nodejs npm && rm -rf /var/lib/apt/lists/*

WORKDIR /srv/shiny-server/shinyappkit-enterprise-demo
COPY . .

RUN Rscript -e "if (file.exists('renv.lock')) renv::restore(prompt = FALSE)"
RUN if [ -f package.json ]; then npm install && npm run build; fi

EXPOSE 3838

CMD ["R", "-e", "shiny::runApp('/srv/shiny-server/shinyappkit-enterprise-demo', host = '0.0.0.0', port = 3838)"]
