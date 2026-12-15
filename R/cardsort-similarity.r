#' Count How Often Each Pair of Cards Was Sorted Together
#'
#' The core summary of an open or closed card sort: for every pair of cards,
#' the number of participants who put both in the same group. Cards that many
#' participants group together are close in their mental model. The result
#' feeds straight into clustering, as in the example, and from there into
#' [plot_dendrogram()].
#'
#' @param cards_table A data frame with one row per card and columns
#'   `card_number` (an ID: number, text or factor) and `card_label` (the name
#'   shown in the result).
#' @param card_sort_table A data frame with one row per card placed by a
#'   participant, and columns `participant`, `card_number` and
#'   `category_label` (the participant's name for the group).
#' @return A square numeric matrix with one row and column per row of
#'   `cards_table`, in that order and named by `card_label`. Cell `[i, j]` is
#'   the number of participants who put cards i and j in the same group. It is
#'   symmetric, and the diagonal is 0.
#' @details Cards are matched to `cards_table` by `card_number`, so the numbers
#'   need not be 1..n or in any order. Rows with a missing `category_label`
#'   are treated as cards the participant didn't place, and ignored. A card
#'   listed twice in the same group by one participant counts once. It is an
#'   error for `cards_table` to repeat a `card_number`, or for
#'   `card_sort_table` to use one that isn't in `cards_table`.
#' @family card sorting functions
#' @examples
#' cards <- data.frame(card_number = 1:4,
#'                     card_label = c("Billing", "Invoices", "Profile", "Password"))
#' sorts <- data.frame(participant    = rep(c("P1", "P2", "P3"), each = 4),
#'                     card_number    = rep(1:4, 3),
#'                     category_label = c("Money", "Money", "Me", "Me",
#'                                        "Pay", "Pay", "Account", "Account",
#'                                        "Admin", "Admin", "Admin", "Security"))
#' sim <- compute_similarity_matrix(cards, sorts)
#' sim
#'
#' # Turn agreement into distance (0 = always together) and cluster
#' clusters <- hclust(as.dist(1 - sim / 3), method = "average")
#' plot_dendrogram(clusters, nclusters = 2, data_name = "the example card sort")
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
