# sd_question() reads `type`, `label` and `option` from a questions.yml file
# when they are not given. `type` and `option` are required, but a question
# without a `label` is valid, so a missing label alone must not need the file.

with_dir <- function(dir, code) {
  old <- setwd(dir)
  on.exit(setwd(old))
  force(code)
}

new_dir <- function() {
  dir <- tempfile("sd-question-yml-")
  dir.create(dir)
  dir
}

test_that("a question without a label needs no questions.yml", {
  with_dir(new_dir(), {
    expect_false(file.exists("questions.yml"))
    out <- sd_question(
      id = "regime",
      type = "matrix",
      row = c("Fish" = "fish", "Dog" = "dog"),
      option = c("One", "Two")
    )
    expect_s3_class(out, "shiny.tag")
    out <- sd_question(id = "pet", type = "mc", option = c("Cat", "Dog"))
    expect_s3_class(out, "shiny.tag")
  })
})

test_that("a missing label is not an error when questions.yml lacks the question", {
  dir <- new_dir()
  writeLines(
    c("other:", "  type: mc", "  label: Other", "  options:", "    A: a"),
    file.path(dir, "questions.yml")
  )
  with_dir(dir, {
    out <- sd_question(id = "pet", type = "mc", option = c("Cat", "Dog"))
    expect_s3_class(out, "shiny.tag")
  })
})

test_that("a missing label is still read from questions.yml", {
  dir <- new_dir()
  writeLines(
    c("pet:", "  type: mc", "  label: Favourite pet", "  options:", "    A: a"),
    file.path(dir, "questions.yml")
  )
  with_dir(dir, {
    out <- sd_question(id = "pet", type = "mc", option = c("Cat", "Dog"))
    expect_match(as.character(out), "Favourite pet", fixed = TRUE)
  })
})

test_that("a missing type or option still needs questions.yml", {
  with_dir(new_dir(), {
    expect_error(
      sd_question(id = "pet", label = "Pet", option = c("Cat", "Dog")),
      "yml file 'questions.yml' not found for question pet"
    )
    expect_error(
      sd_question(id = "pet", type = "mc", label = "Pet"),
      "yml file 'questions.yml' not found for question pet"
    )
  })
  dir <- new_dir()
  writeLines(
    c("other:", "  type: mc", "  label: Other", "  options:", "    A: a"),
    file.path(dir, "questions.yml")
  )
  with_dir(dir, {
    expect_error(
      sd_question(id = "pet", type = "mc", label = "Pet"),
      "Question 'pet' not found in yml file questions.yml"
    )
  })
})

test_that("a missing label is an error when the yml file is set explicitly", {
  dir <- new_dir()
  writeLines(
    c("other:", "  type: mc", "  label: Other", "  options:", "    A: a"),
    file.path(dir, "custom.yml")
  )
  with_dir(dir, {
    expect_error(
      sd_question(
        id = "pet", type = "mc", option = c("Cat", "Dog"), yml = "typo.yml"
      ),
      "yml file 'typo.yml' not found for question pet"
    )
    expect_error(
      sd_question(
        id = "pet", type = "mc", option = c("Cat", "Dog"), yml = "custom.yml"
      ),
      "Question 'pet' not found in yml file custom.yml"
    )
    # Nothing is missing, so the file isn't needed
    out <- sd_question(
      id = "pet", type = "mc", label = "Pet", option = c("Cat", "Dog"),
      yml = "typo.yml"
    )
    expect_s3_class(out, "shiny.tag")
  })
})
