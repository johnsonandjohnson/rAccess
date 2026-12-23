test_that("reading from a sample config file!!", {
  temp_dir <- tempdir()
  expect_message(use_config(file_name = "wrong_rAccess.yml", temp_dir),
                 "Config file NOT AVAILABLE")
  expect_true(use_config(file_name = "sample_rAccess.yml", temp_dir))
  expect_no_error(
    rAccess$new(
      user = "UserID",
      config = file.path(temp_dir, "sample_rAccess.yml")
    )
  )
})

test_that("rAccess resolves relative config paths from working directory", {
  work_dir <- tempfile("rAccess_config_")
  dir.create(work_dir)
  expect_true(use_config(file_name = "sample_rAccess.yml", path = work_dir))

  old_dir <- setwd(work_dir)
  on.exit(
    {
      setwd(old_dir)
      unlink(work_dir, recursive = TRUE)
    },
    add = TRUE
  )

  expect_no_error(
    iam <- rAccess$new(user = "UserID", config = "sample_rAccess.yml")
  )
  expect_identical(iam$app_name, "demoApp")
})
