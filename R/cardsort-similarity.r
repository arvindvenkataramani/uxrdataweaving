#' Compute a Similarity Matrix from Card Sort Data
#'
#' This function computes a similarity matrix based on card sort data, which helps in understanding
#' how often different cards are grouped together by different participants.
#'
#' @param cards_table A data frame with at least two columns: `card_number` and `card_label`,
#' which contain the identifiers (numbers or strings) and display labels for the cards, respectively.
#' @param card_sort_table A data frame representing the card sort results, expected to have
#' columns for `participant`, `card_number`, and `category_label`, where each row represents
#' a card placed in a category by a participant.
#' @return A square matrix with one row and column per row of `cards_table`, in that order and
#' named by `card_label`. Element (i, j) is the number of participants who placed cards i and j
#' in the same category.
#' @details
#' Cards in `card_sort_table` are matched to `cards_table` by `card_number`, so card numbers need
#' not be 1..n or in any order. Rows with a missing `category_label` are treated as unplaced cards
#' and ignored. A card that is listed twice in the same category by one participant is counted once.
#' The diagonal of the matrix is zero.
#'
#' It is an error for `cards_table` to repeat a `card_number`, or for `card_sort_table` to use a
#' `card_number` that is not in `cards_table`.
#'
#' @examples
#' cards <- data.frame(card_number = 1:3, card_label = c("A", "B", "C"))
#' sorts <- data.frame(participant = c(1, 1, 1, 2, 2, 2),
#'                     card_number = c(1, 2, 3, 1, 2, 3),
#'                     category_label = c("X", "X", "Y", "Y", "Y", "X"))
#' sim_matrix <- compute_similarity_matrix(cards, sorts)
#' # Both participants put cards A and B together, so sim_matrix["A", "B"] is 2.
#' # No one put C with A or B, so those cells are 0.
#' @export
compute_similarity_matrix <- function(cards_table, card_sort_table) {
  card_ids <- as.character(cards_table$card_number)
  if (anyDuplicated(card_ids))
    stop("cards_table repeats card_number: ", paste(unique(card_ids[duplicated(card_ids)]), collapse = ", "))

  sorts <- card_sort_table[!is.na(card_sort_table$category_label), ]

  # position of each sorted card in cards_table
  card_index <- match(as.character(sorts$card_number), card_ids)
  if (anyNA(card_index))
    stop("card_sort_table has card_number not in cards_table: ",
         paste(unique(sorts$card_number[is.na(card_index)]), collapse = ", "))

  # incidence matrix: one row per participant-category group, one column per card
  group <- interaction(sorts$participant, sorts$category_label, drop = TRUE)
  incidence <- matrix(0, nrow = nlevels(group), ncol = length(card_ids))
  incidence[cbind(as.integer(group), card_index)] <- 1

  # cell (i, j) counts the groups that contain both card i and card j
  similarity_matrix <- crossprod(incidence)
  diag(similarity_matrix) <- 0
  dimnames(similarity_matrix) <- list(cards_table$card_label, cards_table$card_label)

  return(similarity_matrix)
}
