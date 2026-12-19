# Deploy the prepared app to shinyapps.io after registering your account with
# rsconnect::setAccountInfo() in this R installation.

if (!requireNamespace("rsconnect", quietly = TRUE)) {
  stop("Install the deployment package with install.packages('rsconnect').",
       call. = FALSE)
}

app_dir <- "hosted_app"
if (!file.exists(file.path(app_dir, "app.R")) ||
    !file.exists(file.path(app_dir, "data", "app_bundle.rds"))) {
  stop("The hosted app folder is incomplete. Run build_hosted_app.R first.",
       call. = FALSE)
}

accounts <- rsconnect::accounts()
accounts <- accounts[accounts$server == "shinyapps.io", , drop = FALSE]
if (!nrow(accounts)) {
  stop(
    paste(
      "No shinyapps.io account is registered in this R installation.",
      "Create/sign into an account, then register its token with",
      "rsconnect::setAccountInfo() as described in HOSTING.md."
    ),
    call. = FALSE
  )
}

rsconnect::deployApp(
  appDir = app_dir,
  appName = "intentional-walk-decision",
  account = accounts$name[[1]],
  server = "shinyapps.io"
)
