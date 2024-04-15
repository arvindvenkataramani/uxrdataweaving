#' Compute a Similarity Matrix from Card Sort Data
#'
#' This function computes a similarity matrix based on card sort data, which helps in understanding
#' how often different cards are grouped together by different participants.
#'
#' @param cards_table A data frame with at least two columns: `card_number` and `card_label`,
#' which contain the numeric and string identifiers for the cards, respectively.
#' @param card_sort_table A data frame representing the card sort results, expected to have
#' columns for `participant`, `card_number`, and `category_label`, where each row represents
#' a card placed in a category by a participant.
#' @return A square matrix where each element (i, j) represents the count of participants who have
#' placed cards i and j in the same category.
#' @details
#' The function processes data assuming:
#' - There is one row per card per group per participant.
#' - The dataset contains unique participant identifiers.
#' - Cards are identified by both a number and a string, and are provided in `cards_table`.
#' - All cards grouped by a participant are listed consecutively (though the function may handle deviations).
#'
#' It initializes a similarity matrix with dimensions equal to the number of unique cards, then iterates
#' through each participant's categorizations to update counts for pairs of cards that are grouped together.
#' The diagonal of the matrix is set to zero since it represents card similarity with itself.
#'
#' @examples
#' cards <- data.frame(card_number = 1:3, card_label = c("A", "B", "C"))
#' sorts <- data.frame(participant = c(1, 1, 1, 2, 2, 2),
#'                     card_number = c(1, 2, 3, 1, 2, 3),
#'                     category_label = c("X", "X", "Y", "Y", "Y", "X"))
#' sim_matrix <- compute_similarity_matrix(cards, sorts)
#' # The resulting matrix will show higher similarity counts for cards 1 and 2 by participant 1,
#' # and cards 2 and 3 by participant 2, across different category labels.
#' @export


compute_similarity_matrix <- function(cards_table, card_sort_table) {
  # Get unique card numbers and labels
  card_numbers <- unique(cards_table$card_number)
  card_labels <- unique(cards_table$card_label)
  
  # Initialize similarity matrix
  similarity_matrix <- matrix(0, nrow = length(card_numbers), ncol = length(card_numbers))

  # Set row and column names
  rownames(similarity_matrix) <- card_labels
  colnames(similarity_matrix) <- card_labels
  
  
  # Loop through each participant
  for (participant_id in unique(card_sort_table$participant)) {
    participant_data <- card_sort_table[card_sort_table$participant == participant_id, ]
    
    # Loop through each category
    for (category_label in unique(participant_data$category_label)) {
      category_cards <- participant_data$card_number[participant_data$category_label == category_label]
      
      # Update similarity matrix
      for (i in 1:(length(category_cards) - 1)) {
        for (j in (i+1):length(category_cards)) {
          card1 <- category_cards[i]
          card2 <- category_cards[j]
          similarity_matrix[card1, card2] <- similarity_matrix[card1, card2] + 1
          similarity_matrix[card2, card1] <- similarity_matrix[card2, card1] + 1
        }
      }
    }
  }
  
  # Set diagonal elements to zero
  diag(similarity_matrix) <- 0
  
  return(similarity_matrix)
}
