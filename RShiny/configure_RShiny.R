# EXTERNAL

rsconnect::addServer(
  "https://w0lxdshyprd1c01.worldbank.org:443/",
  name = "datanalytics.worldbank.org")

rsconnect::connectApiUser(
  server  = "datanalytics.worldbank.org",
  account = "Sparandekar",
  apiKey  = "NBZflR6cJETi31J4RyN6uO6gyuSlzcJb")

#rsconnect::accounts()
library(rsconnect)

rsconnect::deployApp(
  appDir        = "D:/Country/Brazil/TechBrazil/RShiny/Produtos2",
  appPrimaryDoc = "BM_FGV_Propag2.R",
  appName       = "Produtos2",
  account       = "Sparandekar",
  server        = "datanalytics.worldbank.org",
  forceUpdate   = TRUE,
  launch.browser = TRUE
)