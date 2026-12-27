# Sessions created with an ID that is given by users, see
# `new_session(session_id = )` and `assert_session_id()`

valid_id <- "session-261227-031350-EST-AB12"

# Evaluates `expr` with `root` being the default session root
with_session_root <- function(root, expr) {
  old_root <- ravepipeline::raveio_getopt("ravedash_session_root", default = NA)
  on.exit({
    ravepipeline::raveio_setopt("ravedash_session_root", old_root, .save = FALSE)
  })
  ravepipeline::raveio_setopt("ravedash_session_root", root, .save = FALSE)
  force(expr)
}

test_that("assert_session_id accepts a new ID and creates nothing", {
  root <- tempfile("ravedash-sessions-")
  expect_identical(assert_session_id(valid_id, app_root = root), valid_id)
  expect_false(file.exists(root))
})

test_that("assert_session_id rejects IDs that do not match the pattern", {
  root <- tempfile("ravedash-sessions-")
  invalid_ids <- list(
    NULL,
    NA_character_,
    1,
    "",
    "my-session",
    c(valid_id, valid_id),
    # four-digit year, missing time zone, lower-case suffix, trailing line break
    "session-20261227-031350-EST-AB12",
    "session-261227-031350-AB12",
    "session-261227-031350-EST-ab12",
    paste0(valid_id, "\n")
  )
  for (id in invalid_ids) {
    expect_error(
      assert_session_id(id, app_root = root),
      "Invalid session ID",
      info = deparse(id)
    )
  }
})

test_that("session IDs cannot contain characters that are illegal in file names", {
  root <- tempfile("ravedash-sessions-")
  illegal_chars <- c("/", "\\", ":", "*", "?", "\"", "<", ">", "|",
                     "\n", "\r", "\t", "\001", "\177")
  for (char in illegal_chars) {
    id <- paste0("session-261227-031350-E", char, "T-AB12")
    expect_error(
      assert_session_id(id, app_root = root),
      "Invalid session ID",
      info = deparse(id)
    )
  }
})

test_that("session IDs cannot point to a folder outside of the session root", {
  base_dir <- tempfile("ravedash-sessions-")
  on.exit(unlink(base_dir, recursive = TRUE))
  root <- file.path(base_dir, "root")
  outside <- file.path(base_dir, "x-AB12")
  dir.create(outside, recursive = TRUE)
  # so that the relative path can be resolved
  dir.create(file.path(root, "session-261227-031350-"), recursive = TRUE)
  id <- "session-261227-031350-/../../x-AB12"

  with_session_root(root, {
    expect_error(use_session(id), "Invalid session ID")
    expect_false(remove_session(id))
  })
  expect_true(dir.exists(outside))
})

test_that("session IDs are valid in all time zones", {
  skip_on_cran()
  times <- as.POSIXct(c("2026-01-01 12:00:00", "2026-07-01 12:00:00"), tz = "UTC")
  ids <- unlist(lapply(OlsonNames(), function(tz) {
    strftime(times, "session-%y%m%d-%H%M%S-%Z-AB12", tz = tz)
  }))
  # time zones can also be spelled out
  ids <- c(ids, "session-261227-031350-Eastern Standard Time-AB12")
  expect_identical(ids[!grepl(SESSION_PATTERN, ids)], character(0L))
})

test_that("assert_session_id rejects the ID of an existing session", {
  root <- tempfile("ravedash-sessions-")
  on.exit(unlink(root, recursive = TRUE))
  dir.create(file.path(root, valid_id), recursive = TRUE)

  expect_error(assert_session_id(valid_id, app_root = root), "already exists")
})

# Evaluates `expr` with a minimal 'RAVE' installation (one pipeline and one
# module) in a temporary directory, so that `new_session` neither needs the
# actual installation nor writes to the user's directories
with_demo_installation <- function(expr) {
  base_dir <- tempfile("ravedash-demo-")
  data_dir <- file.path(base_dir, "R", "raveio")
  pipeline_dir <- file.path(data_dir, "pipelines", "demo")
  module_dir <- file.path(data_dir, "shidashi_modules", "modules", "demo")
  template_dir <- file.path(data_dir, "rave-pipelines", "R")
  for (path in c(pipeline_dir, module_dir, template_dir)) {
    dir.create(path, recursive = TRUE)
  }
  file.create(file.path(pipeline_dir, c("common.R", "make-main.R")))
  file.create(file.path(module_dir, "server.R"))
  writeLines(
    c("modules:", "  demo:", "    order: 1", "    label: Demo"),
    file.path(data_dir, "shidashi_modules", "modules.yaml")
  )

  old_data_dir <- Sys.getenv("R_USER_DATA_DIR", unset = NA)
  old_pipeline_root <- ravepipeline::pipeline_root()
  old_comment_dir <- ravepipeline::raveio_getopt("comment_dir")
  on.exit({
    if (is.na(old_data_dir)) {
      Sys.unsetenv("R_USER_DATA_DIR")
    } else {
      Sys.setenv("R_USER_DATA_DIR" = old_data_dir)
    }
    ravepipeline::pipeline_root(old_pipeline_root)
    ravepipeline::raveio_setopt("comment_dir", old_comment_dir, .save = FALSE)
    unlink(base_dir, recursive = TRUE)
  })
  Sys.setenv("R_USER_DATA_DIR" = base_dir)
  ravepipeline::pipeline_root(file.path(data_dir, "pipelines"))
  ravepipeline::raveio_setopt(
    "comment_dir", file.path(base_dir, "comments"), .save = FALSE)

  force(expr)
}

test_that("new_session creates a session with the given ID", {
  skip_on_cran()
  root <- tempfile("ravedash-sessions-")
  on.exit(unlink(root, recursive = TRUE))

  with_demo_installation({
    sess <- new_session(app_root = root, session_id = valid_id)
  })

  expect_s3_class(sess, "rave-dash-session")
  expect_identical(sess$session_id, valid_id)
  expect_identical(list.files(root), valid_id)
  expect_true(file.exists(file.path(root, valid_id, "modules", "demo", "server.R")))
  expect_identical(use_session(valid_id, app_root = root)$app_path, sess$app_path)
})

test_that("new_session refuses the ID of an existing session and keeps its files", {
  skip_on_cran()
  root <- tempfile("ravedash-sessions-")
  on.exit(unlink(root, recursive = TRUE))
  # creating a session replaces the `modules` folder
  user_file <- file.path(root, valid_id, "modules", "user-file.txt")
  dir.create(dirname(user_file), recursive = TRUE)
  file.create(user_file)

  with_demo_installation({
    expect_error(
      new_session(app_root = root, session_id = valid_id),
      "already exists"
    )
  })
  expect_true(file.exists(user_file))
})

test_that("new_session refuses an invalid ID and creates nothing", {
  skip_on_cran()
  root <- tempfile("ravedash-sessions-")
  on.exit(unlink(root, recursive = TRUE))

  with_demo_installation({
    expect_error(
      new_session(app_root = root, session_id = "my-session"),
      "Invalid session ID"
    )
  })
  expect_false(file.exists(root))
})

test_that("new_session generates an ID by default", {
  skip_on_cran()
  root <- tempfile("ravedash-sessions-")
  on.exit(unlink(root, recursive = TRUE))

  with_demo_installation({
    sess <- new_session(app_root = root)
  })
  expect_match(sess$session_id, SESSION_PATTERN)
  expect_identical(list.files(root), sess$session_id)
})

test_that("remove_session removes a session object from its own folder", {
  base_dir <- tempfile("ravedash-sessions-")
  on.exit(unlink(base_dir, recursive = TRUE))
  # sessions with the same ID under the default and a custom root
  default_path <- file.path(base_dir, "default", valid_id)
  custom_path <- file.path(base_dir, "custom", valid_id)
  dir.create(default_path, recursive = TRUE)
  dir.create(custom_path, recursive = TRUE)

  with_session_root(dirname(default_path), {
    sess <- use_session(valid_id, app_root = dirname(custom_path))
    expect_true(remove_session(sess))
    # the session has been removed, and there is nothing to remove
    expect_false(remove_session(sess))
  })
  expect_false(dir.exists(custom_path))
  expect_true(dir.exists(default_path))
})

test_that("remove_session finds session IDs under the default session root", {
  root <- tempfile("ravedash-sessions-")
  on.exit(unlink(root, recursive = TRUE))
  another_id <- "session-261227-031350-EST-CD34"
  dir.create(file.path(root, valid_id), recursive = TRUE)
  dir.create(file.path(root, another_id))

  with_session_root(root, {
    expect_true(remove_session(valid_id))
    expect_identical(list.files(root), another_id)
    remove_all_sessions()
    expect_identical(list.files(root), character(0L))
  })
})
