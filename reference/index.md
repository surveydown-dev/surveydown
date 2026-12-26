# Package index

## Survey Data

- [`sd_db_config()`](https://pkg.surveydown.org/reference/sd_db_config.md)
  : Configure database settings
- [`sd_db_connect()`](https://pkg.surveydown.org/reference/sd_db_connect.md)
  : Connect to a database for storing survey responses
- [`sd_get_data()`](https://pkg.surveydown.org/reference/sd_get_data.md)
  : Fetch data from a database table with automatic reactivity detection

## Control Logic

- [`sd_show_if()`](https://pkg.surveydown.org/reference/sd_show_if.md) :
  Define show conditions for survey questions and pages
- [`sd_skip_if()`](https://pkg.surveydown.org/reference/sd_skip_if.md) :
  Define skip conditions for survey pages
- [`sd_stop_if()`](https://pkg.surveydown.org/reference/sd_stop_if.md) :
  Define stop conditions for survey questions

## Server

- [`sd_server()`](https://pkg.surveydown.org/reference/sd_server.md) :
  Server logic for a surveydown survey
- [`sd_store_value()`](https://pkg.surveydown.org/reference/sd_store_value.md)
  : Store a value in the survey data
- [`sd_copy_value()`](https://pkg.surveydown.org/reference/sd_copy_value.md)
  : Create a copy of a value
- [`sd_reactive()`](https://pkg.surveydown.org/reference/sd_reactive.md)
  : Create a reactive value that is also stored in survey data
- [`sd_get_url_pars()`](https://pkg.surveydown.org/reference/sd_get_url_pars.md)
  : Get URL Parameters in a 'shiny' Application
- [`sd_is_answered()`](https://pkg.surveydown.org/reference/sd_is_answered.md)
  : Check if a question is answered

## Survey UI

- [`sd_question()`](https://pkg.surveydown.org/reference/sd_question.md)
  : Create a survey question
- [`sd_question_custom()`](https://pkg.surveydown.org/reference/sd_question_custom.md)
  : Create a Custom Question with a Shiny Widget
- [`sd_nav()`](https://pkg.surveydown.org/reference/sd_nav.md) : Create
  Navigation Buttons for Survey Pages
- [`sd_output()`](https://pkg.surveydown.org/reference/sd_output.md) :
  Output Function for Displaying reactive objects and values
- [`sd_close()`](https://pkg.surveydown.org/reference/sd_close.md) :
  Create a 'Close' Button to Exit the Survey
- [`sd_redirect()`](https://pkg.surveydown.org/reference/sd_redirect.md)
  : Create a Redirect Element for 'shiny' Applications
- [`sd_completion_code()`](https://pkg.surveydown.org/reference/sd_completion_code.md)
  : Generate a Random Completion Code
- [`sd_display_question()`](https://pkg.surveydown.org/reference/sd_display_question.md)
  : Create a placeholder for a reactive survey question
- [`sd_display_value()`](https://pkg.surveydown.org/reference/sd_display_value.md)
  : Display the value of a survey question
- [`sd_ui()`](https://pkg.surveydown.org/reference/sd_ui.md) : Create
  the UI for a surveydown survey

## Utilities

- [`sd_create_survey()`](https://pkg.surveydown.org/reference/sd_create_survey.md)
  : Create a new survey template
- [`sd_build()`](https://pkg.surveydown.org/reference/sd_build.md) :
  Build a survey without running it
- [`sd_include_folder()`](https://pkg.surveydown.org/reference/sd_include_folder.md)
  : Include a folder to the 'shiny' resource path
- [`sd_add_page()`](https://pkg.surveydown.org/reference/sd_add_page.md)
  : Add a Page Template to the Current Document
- [`sd_add_question()`](https://pkg.surveydown.org/reference/sd_add_question.md)
  : Add a Question Template to the Current Document
- [`sd_page_gadget()`](https://pkg.surveydown.org/reference/sd_page_gadget.md)
  : Show a Shiny gadget for entering a page ID
- [`sd_question_gadget()`](https://pkg.surveydown.org/reference/sd_question_gadget.md)
  : Show a Shiny gadget for selecting a question type
- [`sd_sanitize_names()`](https://pkg.surveydown.org/reference/sd_sanitize_names.md)
  : Sanitize Names for Survey IDs and Database Columns
- [`sd_values()`](https://pkg.surveydown.org/reference/sd_values.md) :
  Access question values from survey responses
- [`sd_value()`](https://pkg.surveydown.org/reference/sd_value.md) :
  Access question values from survey responses (alias)

## Version Control

- [`sd_version()`](https://pkg.surveydown.org/reference/sd_version.md) :
  Check Surveydown Version

## Depreciated

- [`sd_dashboard()`](https://pkg.surveydown.org/reference/sd_dashboard.md)
  : Depreciated Survey Dashboard
- [`sd_database()`](https://pkg.surveydown.org/reference/sd_database.md)
  : Connect to a 'PostgreSQL' Database with Automatic Cleanup
- [`sd_setup()`](https://pkg.surveydown.org/reference/sd_setup.md) :
  Required Set Up Function
- [`sd_create_messages()`](https://pkg.surveydown.org/reference/sd_create_messages.md)
  : Create a messages template file
- [`sd_set_password()`](https://pkg.surveydown.org/reference/sd_set_password.md)
  : Set password for surveydown survey
- [`sd_skip_forward()`](https://pkg.surveydown.org/reference/sd_skip_forward.md)
  : Define forward skip conditions for survey pages (Deprecated)
- [`sd_next()`](https://pkg.surveydown.org/reference/sd_next.md) :
  Create a 'Next' Button for Page Navigation
