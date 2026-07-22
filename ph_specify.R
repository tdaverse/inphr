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
spec <- ph_specify(trefoils1[1:5], trefoils2[1:5])
