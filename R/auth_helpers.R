# Desktop login check
#
# Desktop app only. With login on, the Electron shell signs a short-lived token
# for each request and gives R the key through SHINY_HMAC_SECRET (bootstrap.R
# stores it as the idep.shiny_hmac_secret option). The website and a desktop
# app with login off have no key, so none of this runs there. Ported from
# iDEP's R/auth_helpers.R.
#
#   verify_shiny_jwt()             check a token, return its claims or NULL
#   shiny_identity_from_session()  the same, for a session's request header
#   has_feature()                  TRUE if the signed-in user has a Pro feature,
#                                  e.g. has_feature(session, "shinygo.premium")
# ----------------------------------------------------------------------------

# Returns the claims (email, tier, features, ...), or NULL if the token is
# missing, badly signed, expired, or not from the desktop app. jose checks the
# HS256 signature but not reliably exp, so expiry, issuer and audience are
# checked here. The issuer and audience names are shared with iDEP's hmac.js.
verify_shiny_jwt <- function(jwt,
                             secret = getOption("idep.shiny_hmac_secret", "")) {
  if (!nzchar(secret) || !nzchar(jwt)) return(NULL)
  if (!requireNamespace("jose", quietly = TRUE)) {
    warning("jose package not installed; cannot verify Shiny JWT")
    return(NULL)
  }

  tryCatch({
    claims <- jose::jwt_decode_hmac(jwt, secret = charToRaw(secret))

    # exp may come back as epoch seconds or POSIXct; as.numeric handles both.
    exp <- suppressWarnings(as.numeric(claims$exp))
    if (length(exp) != 1 || is.na(exp) || as.numeric(Sys.time()) >= exp) return(NULL)

    if (!identical(claims$iss, "idep-electron")) return(NULL)
    if (!identical(claims$aud, "idep-shiny"))    return(NULL)

    claims
  }, error = function(e) NULL)
}

shiny_identity_from_session <- function(session) {
  auth_header <- session$request$HTTP_AUTHORIZATION
  if (is.null(auth_header)) return(NULL)
  verify_shiny_jwt(sub("^Bearer\\s+", "", auth_header, ignore.case = TRUE))
}

# FALSE without a desktop login or on the free tier. Nothing uses it yet; it is
# ready for the first ShinyGO Pro feature (Stripe gives Pro users
# "shinygo.premium").
has_feature <- function(session, feature) {
  feature %in% unlist(session$userData$identity$features)
}
