#' Set up Authorization
#'
#' Simplified OAuth2 setup for YouTube Analytics API. This function will automatically
#' detect the required scope based on your needs and provide helpful setup guidance.
#'
#' The function looks for .tubern-oauth in the working directory. If it does
#' not find one, it expects an application ID and a secret, and launches a
#' browser so you can authorize the application.
#'
#' The cache is deliberately not httr's shared .httr-oauth file. tubern
#' authenticates with httr2 since 0.6.0, and other packages in the same
#' working directory still read .httr-oauth expecting httr tokens.
#'
#' @param app_id Client ID from Google Cloud Console; required; no default
#' @param app_secret Client secret from Google Cloud Console; required; no default
#' @param scope Character. One of:
#'   \itemize{
#'     \item \code{"analytics"} - Basic analytics data (views, likes, etc.) - Default
#'     \item \code{"monetary"} - Includes revenue and monetization data
#'     \item \code{"full"} - Full access including group management (create/delete)
#'     \item \code{"auto"} - Use the basic analytics permissions
#'   }
#' @param token Path to the file holding the token. Defaults to
#'   \code{.tubern-oauth} in the working directory.
#' @param setup_guide Logical. Show the setup guide for first-time users
#'   (default: TRUE for interactive sessions)
#' @param reauthenticate If TRUE, sign in again even if a token exists.
#'   Replaces the tubern cache only after successful authorization.
#' @param \dots Additional arguments passed to
#'   \code{\link[httr2]{oauth_flow_auth_code}}
#'
#' @return Sets the google_token option and saves the token file. Called for
#'   those side effects.
#'
#' @export
#'
#' @references \url{https://developers.google.com/youtube/analytics/reference/}
#'
#' @examples
#'  \dontrun{
#'    # Basic setup (will show setup guide first time)
#'    yt_oauth("your-client-id.apps.googleusercontent.com", "your-client-secret")
#'
#'    # Setup with monetary scope for revenue data
#'    yt_oauth("your-client-id.apps.googleusercontent.com", "your-client-secret",
#'             scope = "monetary", token = ".tubern-oauth-monetary")
#'
#'    # Setup with full scope for group management (create/delete groups)
#'    yt_oauth("your-client-id.apps.googleusercontent.com", "your-client-secret",
#'             scope = "full", token = ".tubern-oauth-full")
#'
#'    # Skip setup guide
#'    yt_oauth("your-client-id.apps.googleusercontent.com", "your-client-secret",
#'             setup_guide = FALSE)
#' }

yt_oauth <- function(app_id = NULL, app_secret = NULL,
                     scope = "analytics", token = ".tubern-oauth",
                     setup_guide = interactive(), ..., reauthenticate = FALSE) {

  assert_string(scope, .var.name = "scope")
  assert_string(token, .var.name = "token")
  assert_flag(setup_guide)
  assert_flag(reauthenticate)
  scopes <- .get_oauth_scopes(scope)

  if (!file.exists(token) && identical(token, ".tubern-oauth") && file.exists(".httr-oauth")) {
    tubern_inform("Leaving .httr-oauth untouched. Use yt_oauth(app_id, app_secret) for tubern.")
  }

  if (setup_guide && !file.exists(token) && is.null(app_id)) {
    .show_oauth_setup_guide()
    return(invisible())
  }

  if (file.exists(token)) {
    saved <- .read_token_file(token)
    if (!reauthenticate && (!.token_expired(saved) || !is.null(saved$refresh_token))) {
      if (!missing(scope)) {
        granted <- unlist(strsplit(as.character(saved$scope), " ", fixed = TRUE))
        if (!all(scopes %in% granted)) {
          tubern_abort(
            "Unverified scope. Use another token path or reauthenticate = TRUE.",
            class = "auth"
          )
        }
      }
      tubern_inform("Using existing authentication token")
      options(google_token = saved, tubern.oauth_client = NULL)
      if (!is.null(app_id) && !is.null(app_secret)) {
        # Keep the client around so an expired token can be refreshed.
        options(tubern.oauth_client = .oauth_client(app_id, app_secret))
      }
      return(invisible())
    }
  }

  if (is.null(app_id) || is.null(app_secret)) {
    tubern_abort(
      c(
        "OAuth credentials required. Please provide app_id and app_secret.",
        "Need help? Run yt_oauth() with no parameters to see the setup guide."
      ),
      class = "auth"
    )
  }

  assert_string(app_id, .var.name = "app_id")
  assert_string(app_secret, .var.name = "app_secret")

  if (!grepl("\\.apps\\.googleusercontent\\.com$", app_id)) {
    tubern_warn("app_id should end with '.apps.googleusercontent.com'")
  }

  client <- .oauth_client(app_id, app_secret)
  tubern_inform(paste("Setting up OAuth with scope:", scope))
  tubern_inform("Opening browser for authentication...")

  google_token <- tryCatch(
    oauth_flow_auth_code(
      client,
      auth_url = .oauth_auth_url,
      scope = paste(scopes, collapse = " "),
      ...
    ),
    error = function(e) {
      tubern_abort(
        c(
          paste("OAuth setup failed:", conditionMessage(e)),
          "Check your app_id and app_secret, and ensure YouTube Analytics API is enabled."
        ),
        class = "auth"
      )
    }
  )

  .save_token_file(google_token, token)
  options(google_token = google_token, tubern.oauth_client = client)
  tubern_inform("Authentication successful!")

  tryCatch({
    yt_check_token()
    tubern_inform("Token validation successful")
  }, error = function(e) {
    tubern_warn(
      paste(
        "Token created but validation failed. You may need to enable the",
        "YouTube Analytics API in the Google Cloud Console."
      )
    )
  })
}

#' Get OAuth scopes based on scope parameter
#' @param scope Scope parameter from yt_oauth
#' @return Character vector of OAuth scope URLs
#' @keywords internal
#' @noRd
.get_oauth_scopes <- function(scope) {
  switch(scope,
    "analytics" = c(
      "https://www.googleapis.com/auth/yt-analytics.readonly",
      "https://www.googleapis.com/auth/youtube.readonly"
    ),
    "monetary" = c(
      "https://www.googleapis.com/auth/yt-analytics-monetary.readonly",
      "https://www.googleapis.com/auth/youtube.readonly"
    ),
    "full" = c(
      "https://www.googleapis.com/auth/yt-analytics.readonly",
      "https://www.googleapis.com/auth/youtube"
    ),
    "auto" = c(
      "https://www.googleapis.com/auth/yt-analytics.readonly",
      "https://www.googleapis.com/auth/youtube.readonly"
    ),
    tubern_abort(
      "Invalid scope. Use 'analytics', 'monetary', 'full', or 'auto'",
      class = "parameter"
    )
  )
}

#' Show OAuth setup guide for first-time users
#' @keywords internal
#' @noRd
.show_oauth_setup_guide <- function() {
  cat("=== YouTube Analytics API Setup Guide ===\n\n")

  cat("To use tubern, you need to set up OAuth2 credentials:\n\n")

  cat("1. Go to Google Cloud Console: https://console.cloud.google.com\n")
  cat("2. Create a new project or select an existing one\n")
  cat("3. Enable the YouTube Analytics API:\n")
  cat("   - Go to 'APIs & Services' > 'Library'\n")
  cat("   - Search for 'YouTube Analytics API'\n")
  cat("   - Click 'Enable'\n\n")

  cat("4. Create OAuth2 credentials:\n")
  cat("   - Go to 'APIs & Services' > 'Credentials'\n")
  cat("   - Click '+ CREATE CREDENTIALS' > 'OAuth client ID'\n")
  cat("   - Choose 'Desktop application'\n")
  cat("   - Give it a name (e.g., 'tubern R client')\n")
  cat("   - Click 'Create'\n\n")

  cat("5. Copy your credentials and run:\n")
  cat("   yt_oauth('your-client-id.apps.googleusercontent.com', 'your-client-secret')\n\n")

  cat(
    "Need help? Visit:",
    "https://developers.google.com/youtube/analytics/registering_an_application\n"
  )
  cat("===========================================\n")
}
