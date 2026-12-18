
# resolve the html extras for a document (dependencies and arbitrary html to
# inject into the document)
html_extras_for_document <- function(knit_meta, runtime, dependency_resolver,
                                     format_deps = NULL) {

  extras <- list()

  # merge the dependencies discovered with the dependencies of this format and
  # dependencies discovered in knit_meta
  all_dependencies <- if (is.null(format_deps)) list() else format_deps
  all_dependencies <- append(all_dependencies, flatten_html_dependencies(knit_meta))
  extras$dependencies <- dependency_resolver(all_dependencies)

  # htmltools records rendered tags$head() content in knitr's metadata.
  extras$in_header <- unlist(flatten_dependencies(
    knit_meta, function(item) inherits(item, "shiny_head")
  ), use.names = FALSE)

  # return extras
  extras
}

# Render the YAML headers with Pandoc before command-line includes replace them.
pandoc_html_yaml_header_args <- function(input, metadata, options) {
  if (!length(metadata[["header-includes"]]) ||
      !any(grepl("^(--include-in-header(=|$)|-H)", options$args))) {
    return()
  }

  # Keep the YAML block as written so Pandoc can parse raw fenced blocks.
  yaml <- partition_yaml_front_matter(read_utf8(input))$front_matter
  if (is.null(yaml)) return()
  input <- as_tmpfile(c(yaml, ""))
  output <- as_tmpfile("")
  template <- as_tmpfile(c("$for(header-includes)$", "$header-includes$", "$endfor$"))
  pandoc_convert(
    input, to = options$to, from = options$from %||% "markdown", output = output,
    options = paste0("--template=", pandoc_path_arg(template))
  )
  pandoc_include_args(in_header = output)
}


# convert html extras to the pandoc args required to include them
pandoc_html_extras_args <- function(extras, self_contained, lib_dir,
                                    output_dir) {

  args <- c()

  # dependencies
  dependencies <- extras$dependencies
  if (length(dependencies) > 0) {
    if (self_contained)
      file <- as_tmpfile(html_dependencies_as_string(dependencies, NULL, NULL))
    else
      file <- as_tmpfile(html_dependencies_as_string(dependencies, lib_dir,
                                                     output_dir))
    args <- c(args, pandoc_include_args(in_header = file))
  }

  # extras
  args <- c(args, pandoc_include_args(
                    in_header = as_tmpfile(extras$in_header),
                    before_body = as_tmpfile(extras$before_body),
                    after_body = as_tmpfile(extras$after_body)))

  args
}
