test_that("get_reserved_ids returns correct reserved IDs", {
  reserved <- surveydown:::get_reserved_ids()

  expect_type(reserved, "character")
  expect_true(length(reserved) > 0)
  expect_true("session_id" %in% reserved)
  expect_true("time_start" %in% reserved)
  expect_true("time_end" %in% reserved)
  expect_true("exit_survey_rating" %in% reserved)
  expect_true("current_page" %in% reserved)
  expect_true("browser" %in% reserved)
  expect_true("ip_address" %in% reserved)
})

test_that("sd_store_value validation logic catches reserved IDs", {
  # Test the validation logic used by sd_store_value
  # This tests that the check is performed correctly
  reserved_ids <- surveydown:::get_reserved_ids()

  # Test each reserved ID would be caught
  for (test_id in c("session_id", "time_start", "time_end",
                     "exit_survey_rating", "current_page",
                     "browser", "ip_address")) {
    expect_true(
      test_id %in% reserved_ids,
      info = paste("Reserved ID", test_id, "should be in the reserved list")
    )
  }

  # Test that non-reserved IDs are allowed
  non_reserved <- c("respondent_id", "user_code", "custom_field", "my_var")
  for (test_id in non_reserved) {
    expect_false(
      test_id %in% reserved_ids,
      info = paste("Non-reserved ID", test_id, "should not be in the reserved list")
    )
  }
})

test_that("check_ids catches reserved IDs in page IDs", {
  page_ids <- c("intro", "session_id", "outro")
  question_ids <- c("q1", "q2")

  expect_error(
    surveydown:::check_ids(page_ids, question_ids),
    "Restricted IDs found.*session_id",
    info = "Should error when page ID uses reserved ID 'session_id'"
  )
})

test_that("check_ids catches reserved IDs in question IDs", {
  page_ids <- c("intro", "outro")
  question_ids <- c("q1", "time_start", "q2")

  expect_error(
    surveydown:::check_ids(page_ids, question_ids),
    "Restricted IDs found.*time_start",
    info = "Should error when question ID uses reserved ID 'time_start'"
  )
})

test_that("check_ids catches multiple reserved IDs", {
  page_ids <- c("intro", "current_page")
  question_ids <- c("browser", "q2")

  expect_error(
    surveydown:::check_ids(page_ids, question_ids),
    "Restricted IDs found",
    info = "Should error when multiple reserved IDs are used"
  )
})

test_that("check_ids catches duplicate question IDs", {
  page_ids <- c("intro", "outro")
  question_ids <- c("q1", "q2", "q1")

  expect_error(
    surveydown:::check_ids(page_ids, question_ids),
    "Duplicate IDs found.*q1",
    info = "Should error when duplicate question IDs exist"
  )
})

test_that("check_ids catches duplicate page IDs", {
  page_ids <- c("intro", "main", "intro")
  question_ids <- c("q1", "q2")

  expect_error(
    surveydown:::check_ids(page_ids, question_ids),
    "Duplicate IDs found.*intro",
    info = "Should error when duplicate page IDs exist"
  )
})

test_that("check_ids catches IDs shared between pages and questions", {
  page_ids <- c("intro", "main", "outro")
  question_ids <- c("q1", "main", "q2")

  expect_error(
    surveydown:::check_ids(page_ids, question_ids),
    "Duplicate IDs found.*main",
    info = "Should error when page and question share the same ID"
  )
})

test_that("check_ids allows valid non-reserved IDs", {
  page_ids <- c("intro", "main", "outro")
  question_ids <- c("q1", "q2", "q3")

  expect_silent(
    surveydown:::check_ids(page_ids, question_ids)
  )
})

test_that("check_ids catches all reserved IDs", {
  reserved_ids <- surveydown:::get_reserved_ids()

  for (reserved_id in reserved_ids) {
    # Test with reserved ID as page ID
    page_ids <- c("intro", reserved_id)
    question_ids <- c("q1", "q2")

    expect_error(
      surveydown:::check_ids(page_ids, question_ids),
      "Restricted IDs found",
      info = paste("Should error for reserved page ID:", reserved_id)
    )

    # Test with reserved ID as question ID
    page_ids <- c("intro", "outro")
    question_ids <- c("q1", reserved_id)

    expect_error(
      surveydown:::check_ids(page_ids, question_ids),
      "Restricted IDs found",
      info = paste("Should error for reserved question ID:", reserved_id)
    )
  }
})

test_that("check_ids error messages are informative", {
  # Test duplicate ID error message
  page_ids <- c("intro", "main", "intro")
  question_ids <- c("q1", "q2")

  expect_error(
    surveydown:::check_ids(page_ids, question_ids),
    "Duplicate IDs found.*intro.*All page IDs and question IDs must be unique",
    info = "Duplicate ID error should be clear and mention uniqueness requirement"
  )

  # Test reserved ID error message
  page_ids <- c("intro", "session_id")
  question_ids <- c("q1", "q2")

  expect_error(
    surveydown:::check_ids(page_ids, question_ids),
    "Restricted IDs found.*session_id.*reserved and should not be used",
    info = "Reserved ID error should explain that IDs are reserved"
  )
})

test_that("sd_sanitize_names converts irregular strings into valid unique SQL names", {
  expect_equal(sd_sanitize_names("var1....low"), "var1_low")
  expect_equal(sd_sanitize_names("q...12"), "q_12")
  expect_equal(sd_sanitize_names("First Name!"), "first_name")
  expect_equal(sd_sanitize_names("my-question"), "my_question")
  expect_equal(sd_sanitize_names("123item"), "x123item")
  expect_equal(sd_sanitize_names("respID"), "resp_id")
  expect_equal(sd_sanitize_names(c("a.b", "a-b", "a_b")), c("a_b", "a_b_2", "a_b_3"))
  expect_equal(sd_sanitize_names(c("", NA, "...")), c("x", "x_2", "x_3"))
  expect_equal(sd_sanitize_names(character(0)), character(0))
  expect_error(sd_sanitize_names(123), "character vector")
})

test_that("check_ids rejects invalid IDs and suggests sd_sanitize_names()", {
  expect_error(
    surveydown:::check_ids(c("intro", "page.1"), c("q1", "q...12")),
    "Invalid IDs found.*page\\.1.*q\\.\\.\\.12.*sd_sanitize_names"
  )
  expect_error(
    surveydown:::check_ids(c("intro"), c("var1....low")),
    "Invalid ID: 'var1\\.\\.\\.\\.low'.*var1_low.*sd_sanitize_names"
  )
  expect_error(
    surveydown:::check_ids(c("intro"), c("my-question")),
    "Invalid ID: 'my-question'.*my_question"
  )
  expect_silent(
    surveydown:::check_ids(c("intro", "Page2", "1page"), c("q_1", "respID", "_q"))
  )
})

test_that("check_ids rejects question IDs that start with a digit", {
  expect_error(
    surveydown:::check_ids("intro", c("q1", "2024_income")),
    "can't start with a number: 2024_income.*'q2024_income'"
  )
})

test_that("check_ids suggests only IDs that are free to use", {
  expect_error(surveydown:::check_ids("p1", "session.id"), "'session_id_2'")
  expect_error(surveydown:::check_ids("p1", c("A_b", "a.b")), "'a_b_2'")
})

test_that("check_ids treats IDs that differ only in case as duplicates", {
  expect_error(
    surveydown:::check_ids("intro", c("Age", "age", "q1")),
    "Duplicate IDs found: Age, age\\..*upper and lower case"
  )
  expect_error(
    surveydown:::check_ids("intro", "Session_ID"),
    "Restricted IDs found: Session_ID"
  )
})

test_that("IDs that PostgreSQL would shorten are rejected", {
  # The longest column name of a question is "time_q_<id>", and PostgreSQL
  # keeps 63 characters
  expect_equal(nchar(paste0("time_q_", strrep("q", 56))), 63)
  expect_silent(surveydown:::check_ids("intro", strrep("q", 56)))
  expect_error(
    surveydown:::check_ids("intro", strrep("q", 57)),
    "ID too long: 'q+' \\(57 characters\\).*limit is 56"
  )
  expect_error(surveydown:::check_ids(strrep("p", 57), "q1"), "ID too long")
  # A matrix row's ID includes the question's
  expect_error(
    sd_question(
      id = strrep("m", 40),
      type = "matrix",
      label = "Rate",
      row = c("Speed" = strrep("r", 20)),
      option = c("Good" = "good")
    ),
    "question ID too long.*61 characters"
  )
  # Stored values have no "time_" column
  expect_error(
    sd_store_value("val", id = strrep("v", 64)),
    "stored value ID too long.*limit is 63"
  )
  expect_error(
    sd_store_value("val", id = strrep("v", 63)),
    "Shiny reactive context"
  )
})

test_that("sd_sanitize_names drops accents on every platform", {
  expect_equal(
    sd_sanitize_names(c(
      "caf\u00e9", "cafe\u0301s", "Gr\u00f6\u00dfe", "na\u00efve r\u00e9sum\u00e9"
    )),
    c("cafe", "cafes", "grosse", "naive_resume")
  )
  expect_equal(sd_sanitize_names("\u5e74\u9f84"), "x")
  expect_equal(sd_sanitize_names("it's"), "it_s")
})

test_that("sd_sanitize_names avoids reserved IDs", {
  expect_equal(sd_sanitize_names("session.id"), "session_id_2")
})

test_that("sd_store_value, sd_reactive, sd_question, and sd_question_custom reject invalid IDs", {
  expect_error(
    sd_store_value("val", id = "var1....low"),
    "Invalid stored value ID: 'var1\\.\\.\\.\\.low'.*var1_low.*sd_sanitize_names"
  )
  expect_error(
    sd_store_value("val", id = ""),
    "Invalid stored value ID.*sd_sanitize_names"
  )
  expect_error(
    sd_store_value("val", id = c("a", "b")),
    "single non-NA character string"
  )

  expect_error(
    sd_reactive("q...12", { 1 + 1 }),
    "Invalid reactive ID: 'q\\.\\.\\.12'.*q_12.*sd_sanitize_names"
  )
  expect_error(
    sd_reactive("session_id", { 1 + 1 }),
    "reserved by surveydown"
  )

  expect_error(
    sd_question(id = "q...12", type = "text", label = "Test"),
    "Invalid question ID: 'q\\.\\.\\.12'.*q_12.*sd_sanitize_names"
  )
  expect_error(
    sd_question(
      id = "quality",
      type = "matrix",
      label = "Rate",
      row = c("Speed" = "speed.1"),
      option = c("Good" = "good")
    ),
    "Invalid question ID: 'quality_speed\\.1'.*quality_speed_1"
  )
  expect_error(
    sd_question_custom(id = "bad-id", label = "Test", output = NULL, value = NULL),
    "Invalid question ID: 'bad-id'.*bad_id.*sd_sanitize_names"
  )
})
