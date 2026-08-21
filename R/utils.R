#' Validate Arguments
#'
#' This function checks whether the provided arguments meet the expected conditions.
#' It ensures that `x` and `fun_message` are not `NULL` and that both are character vectors.
#'
#' @param x A character vector. Must not be `NULL`.
#' @param fun_message A character vector. Must not be `NULL`.
#' @return This function does not return a value. It throws an error if any of the conditions are not met.
#' @importFrom cli cli_abort
.check_args <- function(x, fun_message) {

  if(is.null(x))  {
    cli::cli_abort("`x` must not be NULL")
  }

  if(is.null(fun_message)) {
      cli::cli_abort("`fun_message` must not be NULL")
  }

  x_class <- class(x)
  message_class <- class(fun_message)

  if(x_class != "character") {
    cli::cli_abort(
      c(
        "x" = "`x` must be a character vector",
        "i" = "You have provided an input with class {x_class}")
    )
  }

  if(message_class != "character") {
    cli::cli_abort(
      c(
        "x" = "`fun_message` must be a character vector",
        "i" = "You have provided an input with class {message_class}")
    )
  }

}

#' Check Validity of Datasources
#'
#' Internal function to validate that the `datasources` argument is a list of `DSConnection` objects.
#'
#' @param datasources A list of objects that should all be of class `DSConnection`.
#' @return This function is called for its side effects. It throws an error if the input is not a
#' valid list of `DSConnection` objects.
#' @keywords internal
#' @importFrom cli cli_abort
#' @importFrom methods is
#' @noRd
.check_datasources <- function(datasources) {
  if(!(is.list(datasources) && all(unlist(lapply(datasources, function(d) {is(d,"DSConnection")}))))){
    cli::cli_abort(
      c(
        "'Datasources' must be a list of objects with class `DSConnection`"
      ), call = NULL
    )
  }
}


