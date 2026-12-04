#' get_dummy_data
#'
#' This function generate dummy data so that there is one case for one possible
#' total raw score in the test.
#'
#' @param num_items Number of items in the test.
#' @examples
#' a <- get_dummy_data(num_items=60)
#' @export

get_dummy_data <- function(num_items) {

  responses_matrix <- t(
    sapply(0:num_items, function(s) {
      c(rep(1, s), rep(0, num_items - s))
    })
  )

  student_id <- sprintf("S%03d", 0:num_items)
  item_names <- sprintf("Item%02d", 1:num_items)

  dummy_data <- data.frame(student_id, responses_matrix)
  names(dummy_data) <- c("student_id", item_names)

  raw_scores <- rowSums(dummy_data[, -1])

  stopifnot(all(raw_scores == 0:num_items))

  dummy_data
}
