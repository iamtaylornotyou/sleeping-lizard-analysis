## Step 5 · Decide which rows are sleeping green anoles ##
#
# A row on the datasheet is either one lizard or a survey night with no
# lizards. The LIZARDS_YN column should say which, but it is used in
# different ways: "yes", "Yes", "Y", "No", or left blank. Our rule:
#
#   LIZARDS_YN is "yes" or "y" (any case)          -> an anole
#   LIZARDS_YN is "no" or "n" (any case)           -> not an anole
#   LIZARDS_YN is blank, but the row records a     -> an anole (several sites
#     time, a perch type or a perch height              leave the column blank)
#   anything else                                  -> not an anole
#
# "no" also removes non-anole records. For example TN-belmont recorded geckos
# with LIZARDS_YN = "no".
#
# Rows that are not anoles keep their survey information (they are how we know
# a night had zero anoles) but lose their perch height.

classify_rows <- function(rows) {
  yn <- tolower(purrr::map_chr(rows$LIZARDS_YN, cell_to_text))
  has_observation <- !is.na(rows$time) | !is.na(rows$perch_type) |
    !is.na(rows$height_cm) | !is.na(rows$height_set_aside)

  rows |>
    dplyr::mutate(
      is_anole = dplyr::case_when(
        yn %in% c("yes", "y") ~ TRUE,
        yn %in% c("no", "n") ~ FALSE,
        is.na(yn) & has_observation ~ TRUE,
        TRUE ~ FALSE
      ),
      anole_rule = dplyr::case_when(
        yn %in% c("yes", "y") ~ "LIZARDS_YN = yes",
        yn %in% c("no", "n") ~ "LIZARDS_YN = no",
        is.na(yn) & has_observation ~ "blank, but observation recorded",
        is.na(yn) ~ "blank, nothing recorded (no-anole night)",
        TRUE ~ paste0("other value: ", yn)
      ),
      height_cm = dplyr::if_else(is_anole, height_cm, NA_real_)
    )
}
