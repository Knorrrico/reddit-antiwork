

keep <- submissions_total %>%
  filter(id %in% submissions_most_popular$link_id)

list_of_missing <- setdiff(submissions_most_popular$link_id, keep$id)

submissions_total %>%
  filter(id %in% list_of_missing)

list_of_missing
