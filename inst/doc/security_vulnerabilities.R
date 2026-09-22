## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(risk.assessr)

## ----message=FALSE, warning=FALSE, eval=FALSE---------------------------------
# vulns <- get_security_vulnerabilities("commonmark", "1.7")
# vulns

## ----message=FALSE, warning=FALSE, eval=FALSE---------------------------------
# results <- generate_security_vulnerabilities(
#    "commonmark",
#    pkg_ver = "1.7"
# )
# 
# print(results)

## ----message=FALSE, warning=FALSE, eval=FALSE---------------------------------
# result <- risk_assess_pkg(package = "commonmark", version = "1.7")
# result$results$vulnerabilities

