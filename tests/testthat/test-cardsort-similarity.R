sorts_two_participants <- data.frame(
  participant    = c(1, 1, 1, 2, 2, 2),
  card_number    = c(1, 2, 3, 1, 2, 3),
  category_label = c("X", "X", "Y", "Y", "Y", "X")
)

test_that("counts co-occurrences for cards numbered 1..n in order", {
  cards <- data.frame(card_number = 1:3, card_label = c("A", "B", "C"))
  m <- compute_similarity_matrix(cards, sorts_two_participants)
  expect_equal(m["A", "B"], 2)
  expect_equal(m["B", "C"], 0)
  expect_equal(m["A", "C"], 0)
  expect_true(isSymmetric(m))
  expect_equal(unname(diag(m)), c(0, 0, 0))
})

test_that("labels follow card_number, not row order of cards_table", {
  cards <- data.frame(card_number = c(3, 1, 2), card_label = c("C", "A", "B"))
  sorts <- data.frame(participant = 1, card_number = c(1, 2, 3),
                      category_label = c("X", "X", "Y"))
  m <- compute_similarity_matrix(cards, sorts)
  expect_equal(m["A", "B"], 1)
  expect_equal(m["A", "C"], 0)
  expect_equal(m["B", "C"], 0)
})

test_that("card numbers need not be 1..n", {
  cards <- data.frame(card_number = c(101, 102, 103), card_label = c("A", "B", "C"))
  sorts <- data.frame(participant = 1, card_number = c(101, 102, 103),
                      category_label = c("X", "X", "Y"))
  m <- compute_similarity_matrix(cards, sorts)
  expect_equal(m["A", "B"], 1)
  expect_equal(sum(m), 2)
})

test_that("a card numbered 0 is kept", {
  cards <- data.frame(card_number = 0:2, card_label = c("A", "B", "C"))
  sorts <- data.frame(participant = 1, card_number = 0:2, category_label = "X")
  m <- compute_similarity_matrix(cards, sorts)
  expect_equal(m["A", "B"], 1)
  expect_equal(m["A", "C"], 1)
  expect_equal(m["B", "C"], 1)
})

test_that("character and factor card numbers work", {
  cards <- data.frame(card_number = c("c1", "c2", "c3"), card_label = c("A", "B", "C"))
  sorts <- data.frame(participant = 1, card_number = factor(c("c3", "c1", "c2")),
                      category_label = c("X", "X", "Y"))
  m <- compute_similarity_matrix(cards, sorts)
  expect_equal(m["A", "C"], 1)
  expect_equal(m["A", "B"], 0)
})

test_that("duplicate card labels do not break the matrix", {
  cards <- data.frame(card_number = 1:3, card_label = c("A", "A", "C"))
  m <- compute_similarity_matrix(cards, sorts_two_participants)
  expect_equal(dim(m), c(3, 3))
  expect_equal(m[1, 2], 2)
})

test_that("single-card categories and unplaced cards are handled", {
  cards <- data.frame(card_number = 1:3, card_label = c("A", "B", "C"))
  sorts <- data.frame(participant = 1, card_number = c(1, 2, 3),
                      category_label = c("X", "Y", NA))
  m <- compute_similarity_matrix(cards, sorts)
  expect_equal(sum(m), 0)
})

test_that("a card missing from cards_table is an error", {
  cards <- data.frame(card_number = 1:2, card_label = c("A", "B"))
  expect_error(compute_similarity_matrix(cards, sorts_two_participants), "3")
})
