name: Deploy to shinyapps.io

on:
  push:
    branches: [ main ] # Change to 'master' if that is your default branch
  workflow_dispatch:   # Lets you trigger a deploy manually from the Actions tab

jobs:
  deploy:
    runs-on: ubuntu-latest
    steps:
      - name: Checkout repository
        uses: actions/checkout@v4

      - name: Set up R
        uses: r-lib/actions/setup-r@v2
        with:
          r-version: '4.5.2'
          use-public-rspm: true

      - name: Install R dependencies
        uses: r-lib/actions/setup-r-dependencies@v2
        with:
          extra-packages: any::rsconnect, any::shiny, any::remotes, any:cpp11

      - name: Install spade from GitHub
        run: |
          Rscript -e "
            remotes::install_github(
              '${{ github.repository }}',
              ref = '${{ github.sha }}',
              upgrade = 'never'
            )
          "

      - name: Deploy to shinyapps.io
        env:
          SHINYAPPS_TOKEN: ${{ secrets.SHINYAPPS_TOKEN }}
          SHINYAPPS_SECRET: ${{ secrets.SHINYAPPS_SECRET }}
        run: |
          Rscript -e "
            rsconnect::setAccountInfo(
              name = 'queade',
              token = Sys.getenv('SHINYAPPS_TOKEN'),
              secret = Sys.getenv('SHINYAPPS_SECRET')
            )
            rsconnect::deployApp(
              appDir = 'inst/shiny/elicitation_app',
              appName = 'spade',
              account = 'queade',
              appMode = 'shiny',
              forceUpdate = TRUE,
              launch.browser = FALSE
            )
          "
