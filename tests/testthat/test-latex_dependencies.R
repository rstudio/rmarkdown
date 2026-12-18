test_that("optionless LaTeX dependencies skip already loaded packages", {
  dependencies <- list(
    latex_dependency("xcolor, booktabs", extra_lines = "\\color{black}"),
    latex_dependency("geometry", c("a4paper", "margin=1in"))
  )

  expect_identical(
    latex_dependencies_as_string(dependencies),
    paste(
      "\\csname @ifpackageloaded\\endcsname{xcolor}{}{\\usepackage{xcolor}}",
      "\\csname @ifpackageloaded\\endcsname{booktabs}{}{\\usepackage{booktabs}}",
      "\\color{black}",
      "\\usepackage[a4paper,margin=1in]{geometry}",
      sep = "\n"
    )
  )
})
