#' Specify groupings of homology data for later permutation testing
#' 
#' @description
#' `specify_ph()` specifies a two-sample persistence homology dataset by combining two groups 
#' of persistence objects into a single object for downstream inference.
#' 
#' 
#' @param x an object of class `persistence_set` or a `list` consisting only of elements that
#' inherit from `persistence`
#' @param y an object of class `persistence_set` or a `list` consisting only of elements that
#' inherit from `persistence`
#' 
#' @return A three-level `list` that includes the data, groupings, and sample sizes. 
#' The data level of the `list` includes persistence pairs and metadata of each observation.  



ph_specify <- function(x, y) {
  
  check_persistence_set <- function(obj, arg) {
    
    ok <-
      inherits(obj, "persistence_set") ||   
      (
        is.list(obj) &&
          length(obj) > 0 &&
          all(vapply(obj, inherits, logical(1), "persistence"))
      )
    
    if (!ok) {
      cli::cli_abort(
        "{.arg {arg}} must be a persistence_set or a list of persistence objects."
      )
    }
    
    invisible(obj)
  }
  
  check_persistence_set(x, "x")
  check_persistence_set(y, "y")
  
  structure(
    list(
      data = c(x, y),
      groups = factor(c(
        rep("x", length(x)),
        rep("y", length(y))
      )),
      sample_sizes = c(length(x), length(y))
    ),
    class = "inphr_specified"
  )
}

