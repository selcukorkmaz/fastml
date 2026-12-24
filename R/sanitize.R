#' Clean Column Names or Character Vectors by Removing Special Characters
#'
#' This function can operate on either a data frame or a character vector:
#' \itemize{
#'   \item \strong{Data frame}: Detects columns whose names contain any character
#'         that is not a letter, number, or underscore,
#'         removes colons, replaces slashes with underscores, and spaces
#'         with underscores.
#'   \item \strong{Character vector}: Applies the same cleaning rules to every
#'         element of the vector.
#' }
#'
#' @param x A data frame or character vector to be cleaned.
#'
#' @return
#' \itemize{
#'   \item If \code{x} is a data frame: returns a data frame with cleaned column names.
#'   \item If \code{x} is a character vector: returns a character vector with cleaned elements.
#' }
#'
#' @importFrom janitor make_clean_names
#' @importFrom stringr str_detect
#' @export
sanitize <- function(x) {

  # Helper function to detect special characters in a name
  has_special_chars <- function(name) {
    str_detect(name, "[^a-zA-Z0-9_]")
  }

  # Helper function that cleans a vector of names without creating collisions
  clean_names_vector <- function(name_vec) {
    if (length(name_vec) == 0) {
      return(character(0))
    }
    make_clean_names(
      name_vec,
      replace = c(
        ":"     = "",    # Remove colons
        "/"     = "_",   # Replace slashes with underscores
        " "     = "_"    # Replace spaces with underscores
      )
    )
  }

  # If x is a data frame, rename its columns that contain special characters
  # while keeping untouched clean names intact and disambiguating any collisions.
  if (is.data.frame(x)) {
    orig_names <- names(x)
    dirty_mask <- has_special_chars(orig_names)

    if (any(dirty_mask)) {
      cleaned_dirty <- clean_names_vector(orig_names[dirty_mask])
      final_names <- orig_names
      used <- orig_names[!dirty_mask]
      dirty_idx <- which(dirty_mask)
      for (k in seq_along(dirty_idx)) {
        cand <- cleaned_dirty[k]
        if (cand %in% used) {
          suffix <- 2L
          repeat {
            alt <- paste0(cand, "_", suffix)
            if (!(alt %in% used)) {
              cand <- alt
              break
            }
            suffix <- suffix + 1L
          }
        }
        final_names[dirty_idx[k]] <- cand
        used <- c(used, cand)
      }
      names(x) <- final_names
    }
    return(x)

    # If x is a character vector, clean all elements together to ensure uniqueness
  } else if (is.character(x)) {
    return(clean_names_vector(x))

    # Otherwise, throw an error
  } else {
    stop("Input must be a data frame or a character vector.")
  }
}
