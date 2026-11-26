library(tidyverse)
library(openxlsx)

# Paths ----
grade_dir <- file.path("data", "grade")
iclicker_dir <- file.path("data", "iclicker")

# Marshall's first-two-weeks drop, applied to everyone
cutoffs <- tibble(
  semester = c("fall", "spring"),
  cutoff = as.Date(c("2025-08-27", "2026-01-28"))
)

# Gradebook attendance columns ----
grade_files <- list.files(grade_dir, pattern = "\\.csv$", full.names = TRUE) |>
  set_names(\(f) tools::file_path_sans_ext(basename(f)))

# Columns that look like a single attendance session
attendance_pattern <- regex(
  "^(atnd|attend)|attendance|participation|class \\d+ - poll",
  ignore_case = TRUE
)

# Baber's undated poll columns (dates from the LMS)
# Sections had different poll numbers for the same session (each student has N/A in one):
#   Class 10 = Class 7 (9/5); Class 9 = Class 2 (first two weeks)
baber_poll_dates <- c(
  "Class 6 - Poll" = "2025-09-03",
  "Class 7 - Poll" = "2025-09-05",
  "Class 8 - Poll" = "2025-09-08",
  "Class 10 - Poll" = "2025-09-05"
)

# Baber polls that fall in the first two weeks (exact dates not needed)
baber_poll_early <- c("Class 2 - Poll", "Class 4 - Poll", "Class 9 - Poll")

gradebook_crosswalk <- grade_files |>
  map(\(f) {
    names(read_csv(f, n_max = 0, show_col_types = FALSE, name_repair = "minimal"))
  }) |>
  enframe(name = "file", value = "raw_column") |>
  unnest_longer(raw_column) |>
  separate_wider_delim(
    file,
    delim = "-",
    names = c("year", "semester", "teacher"),
    cols_remove = FALSE
  ) |>
  mutate(column = str_remove(raw_column, "\\s*\\(\\d+\\)$")) |>
  filter(
    str_detect(column, attendance_pattern),
    !str_detect(column, regex("iclicker", ignore_case = TRUE)),
    !str_detect(column, "Score$")
  ) |>
  mutate(
    # Baber's poll columns have no M/D, so mdy() warns on those 7; coalesce fills them
    date = suppressWarnings(
      mdy(paste0(str_extract(column, "\\d{1,2}/\\d{1,2}"), "/", year))
    ),
    date = coalesce(date, as.Date(unname(baber_poll_dates[column]))),
    tag_fip = str_detect(column, "\\(FIP\\)"),
    tag_excred = str_detect(column, regex("ExCred", ignore_case = TRUE)),
    source = "gradebook",
    section = NA_character_
  ) |>
  left_join(cutoffs, by = "semester") |>
  mutate(
    counted = case_when(
      column %in% baber_poll_early ~ FALSE,
      tag_fip | tag_excred ~ FALSE,
      is.na(date) ~ NA,
      date <= cutoff ~ FALSE,
      .default = TRUE
    ),
    reason = case_when(
      column %in% baber_poll_early ~ "first two weeks",
      tag_fip ~ "FIP (tagged)",
      tag_excred ~ "extra credit",
      is.na(date) ~ "date needed",
      date <= cutoff ~ "first two weeks",
      .default = NA_character_
    )
  )

# iClicker attendance columns (spring Wood) ----
iclicker_files <- list.files(iclicker_dir, pattern = "\\.csv$", full.names = TRUE) |>
  set_names(\(f) tools::file_path_sans_ext(basename(f)))

# Both sections met on the same 18 dates; 9am skips Class 11 in its numbering
iclicker_session_dates <- as.Date(c(
  "2026-01-21", "2026-01-23", "2026-01-28", "2026-02-02", "2026-02-06",
  "2026-02-09", "2026-02-11", "2026-02-23", "2026-02-25", "2026-03-02",
  "2026-03-09", "2026-03-27", "2026-03-30", "2026-04-01", "2026-04-13",
  "2026-04-15", "2026-04-20", "2026-04-22"
))

iclicker_dates <- tibble(
  section = rep(c("9am", "10am"), each = 18),
  class_num = c(c(1:10, 12:19), 1:18),
  date = rep(iclicker_session_dates, 2)
) |>
  mutate(column = paste0("Class ", class_num, " - Poll")) |>
  select(section, column, date)

iclicker_crosswalk <- iclicker_files |>
  map(\(f) {
    names(read_csv(f, n_max = 0, show_col_types = FALSE, name_repair = "minimal"))
  }) |>
  enframe(name = "file", value = "raw_column") |>
  unnest_longer(raw_column) |>
  separate_wider_delim(
    file,
    delim = "-",
    names = c("year", "semester", "section"),
    cols_remove = FALSE
  ) |>
  filter(str_detect(raw_column, "^Class \\d+ - Poll$")) |>
  mutate(
    column = raw_column,
    teacher = "Wood",
    source = "iclicker"
  ) |>
  left_join(iclicker_dates, by = c("section", "column")) |>
  left_join(cutoffs, by = "semester") |>
  mutate(
    counted = case_when(
      is.na(date) ~ NA,
      date <= cutoff ~ FALSE,
      .default = TRUE
    ),
    reason = case_when(
      is.na(date) ~ "date needed",
      date <= cutoff ~ "first two weeks",
      .default = NA_character_
    )
  )

# Combined column crosswalk ----
crosswalk <- bind_rows(gradebook_crosswalk, iclicker_crosswalk) |>
  select(
    source, file, year, semester, teacher, section,
    raw_column, column, date, counted, reason
  ) |>
  arrange(source, file, date)

# iClicker → gradebook student link (spring Wood) ----
# Gradebook side: Canvas ID plus username from SIS Login ID
wood_gradebook <- read_csv(
  file.path(grade_dir, "2026-spring-Wood.csv"),
  col_types = cols(.default = "c"),
  name_repair = "minimal"
) |>
  filter(!is.na(ID)) |>
  transmute(
    id = ID,
    sis_user = `SIS User ID`,
    key = str_to_lower(str_remove(`SIS Login ID`, "@.*$"))
  )

# iClicker side: username from Email, falling back to Student ID
iclicker_ids <- iclicker_files |>
  map(\(f) read_csv(f, col_types = cols(.default = "c"))) |>
  list_rbind(names_to = "file") |>
  transmute(
    file,
    iclicker_key = str_to_lower(coalesce(str_remove(Email, "@.*$"), `Student ID`)),
    sis_user = if_else(str_detect(`Student ID`, "^\\d{7}$"), `Student ID`, NA_character_)
  )

# Match on username first, then on SIS User ID for anyone left
link_login <- wood_gradebook |>
  inner_join(iclicker_ids, by = join_by(key == iclicker_key), keep = TRUE) |>
  select(id, iclicker_file = file, iclicker_key)

link_sis <- wood_gradebook |>
  filter(!id %in% link_login$id) |>
  inner_join(filter(iclicker_ids, !is.na(sis_user)), by = "sis_user") |>
  select(id, iclicker_file = file, iclicker_key)

# Unmatched on either side are dropped (test student; iClicker drops/switches)
iclicker_link <- bind_rows(link_login, link_sis)

# Checks ----
crosswalk |> count(source, file, reason) |> print(n = Inf)

c(
  n_gradebook = nrow(wood_gradebook),
  n_linked = nrow(iclicker_link),
  n_dup_id = sum(duplicated(iclicker_link$id)),
  n_dup_key = sum(duplicated(iclicker_link[c("iclicker_file", "iclicker_key")]))
)

# Write ----
write.xlsx(
  list(columns = crosswalk, iclicker_link = iclicker_link),
  file.path("data", "attendance-crosswalk.xlsx")
)

# Validate ----
attendance_days <- crosswalk |>
  filter(counted) |>
  distinct(teacher, semester, date) |>
  count(teacher, semester) |>
  mutate(teacher = str_to_title(teacher)) |>
  pivot_wider(names_from = semester, values_from = n) |>
  select(teacher, fall, spring) |>
  arrange(teacher)

attendance_days
