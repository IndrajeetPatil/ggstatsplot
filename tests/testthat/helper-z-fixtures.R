survey_data <- dplyr::tibble(
  `1st survey` = c("Approve", "Approve", "Disapprove", "Disapprove"),
  `2nd survey` = c("Approve", "Disapprove", "Approve", "Disapprove"),
  Counts = c(794L, 150L, 86L, 570L)
)

survey_data_NA <- survey_data
survey_data_NA$Counts[3L] <- NA_integer_

morley_new <- dplyr::mutate(
  datasets::morley,
  Expt = c("1st", "2nd", "3rd", "4th", "5th")[Expt]
) |>
  tibble::as_tibble()

morley_new[c(3L, 23L, 87L), 3L] <- NA_integer_

data_bugs_2 <- dplyr::filter(
  statsExpressions::bugs_long,
  subject <= 30L,
  condition %in% c("HDLF", "HDHF")
)
