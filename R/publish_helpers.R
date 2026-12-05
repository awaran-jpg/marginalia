
# ==================================================
# MARGINALIA — PUBLISHING HELPERS
# ==================================================

MARGINALIA_URL <-
  "https://awaran-jpg.github.io/marginalia"


# --------------------------------------------------
# 1. Identify expected rendered pages
# --------------------------------------------------

marginalia_expected_pages <- function() {

  books <- readr::read_csv(
    "data/books.csv",
    show_col_types = FALSE
  )

  english <- c(
    "index.html",
    "library.html",
    "pages.html",
    "statistics.html",
    sub("\\.qmd$", ".html", books$book_page)
  )

  c(
    english,
    paste0("fr/", english)
  )
}


# --------------------------------------------------
# 2. Validate bilingual website output
# --------------------------------------------------

validate_marginalia <- function(
    output_dir = "_site"
) {

  pages <- marginalia_expected_pages()

  report <- lapply(pages, function(page) {

    path <- file.path(output_dir, page)

    if (!file.exists(path)) {
      stop("Missing rendered page: ", path)
    }

    html <- xml2::read_html(path)

    buttons <- xml2::xml_find_all(
      html,
      '//*[@id="languages-button"]'
    )

    links <- xml2::xml_find_all(
      html,
      '//*[@id="languages-links"]//a'
    )

    navigation <- xml2::xml_find_all(
      html,
      paste0(
        '//*[@id="quarto-header"]',
        '//a[contains(concat(" ", ',
        'normalize-space(@class), " "), ',
        '" nav-link ")]'
      )
    )

    expected <- if (startsWith(page, "fr/")) {
      sub("^fr/", "", page)
    } else {
      paste0("fr/", page)
    }

    expected_url <- paste0(
      MARGINALIA_URL,
      "/",
      expected
    )

    href <- xml2::xml_attr(links, "href")

    valid_destination <-
      length(href) == 1L &&
      identical(unname(href), expected_url)

    data.frame(
      page = page,
      language_selector = length(buttons) == 1L,
      navigation = length(navigation) >= 4L,
      correct_destination = valid_destination
    )
  })

  report <- do.call(rbind, report)

  failed <- report[
    !report$language_selector |
      !report$navigation |
      !report$correct_destination,
    ,
    drop = FALSE
  ]

  if (nrow(failed) > 0L) {
    print(failed)
    stop("Navigation validation failed.")
  }

  # Verify stylesheets in both languages

  hashes <- tools::md5sum(c(
    "styles.css",
    file.path(output_dir, "styles.css"),
    file.path(output_dir, "fr/styles.css")
  ))

  stopifnot(
    !anyNA(hashes),
    length(unique(hashes)) == 1L
  )

  # Ensure raw reflection sources are not published

  published_files <- list.files(
    output_dir,
    recursive = TRUE,
    all.files = TRUE
  )

  stopifnot(
    !any(grepl(
      "(^|/)_reflections(/|$)",
      published_files
    ))
  )

  message(
    "PASS: All ",
    nrow(report),
    " pages have valid bilingual navigation."
  )

  message("PASS: Stylesheets are consistent.")
  message("PASS: Raw reflection files are excluded.")

  invisible(report)
}


# --------------------------------------------------
# 3. Clean production build
# --------------------------------------------------

build_marginalia <- function() {

  stopifnot(
    file.exists("_quarto.yml"),
    file.exists("_quarto-en.yml"),
    file.exists("_quarto-fr.yml"),
    file.exists("data/books.csv")
  )

  # Move existing output outside the project

  if (dir.exists("_site")) {

    backup <- tempfile(
      pattern = "marginalia-site-backup-",
      tmpdir = dirname(normalizePath("."))
    )

    stopifnot(file.rename("_site", backup))

    message("Previous build backed up at: ", backup)
  }

  # Generate a fresh bilingual production website

  babelquarto::render_website(
    project_path = normalizePath("."),
    site_url = MARGINALIA_URL,
    preview = FALSE
  )

  validate_marginalia()

  message("Production build ready for publication.")

  invisible(TRUE)
}


# --------------------------------------------------
# 4. Git command helper
# --------------------------------------------------

marginalia_git <- function(
    args,
    directory = "."
) {

  result <- system2(
    "git",
    args = shQuote(c(
      "-C",
      normalizePath(directory),
      args
    )),
    stdout = TRUE,
    stderr = TRUE
  )

  status <- attr(result, "status")

  if (!is.null(status) && status != 0L) {

    stop(
      paste(result, collapse = "\n"),
      call. = FALSE
    )
  }

  invisible(result)
}


# --------------------------------------------------
# 5. Publish the verified output directly
# --------------------------------------------------

publish_marginalia <- function(save = FALSE) {

  # Validate again immediately before publication

  validate_marginalia()

  if (!save) {

    message(
      "Preview only. Nothing has been published."
    )

    return(invisible(TRUE))
  }

  root <- normalizePath(".")
  output <- normalizePath("_site")

  # Require publication from the main source branch

  branch <- marginalia_git(
    c("branch", "--show-current"),
    root
  )

  if (!identical(branch, "main")) {
    stop("Switch to main before publishing.")
  }

  # Fetch the current deployment branch

  marginalia_git(
    c("fetch", "origin", "gh-pages"),
    root
  )

  # Create an isolated Git worktree

  deployment <- tempfile(
    "marginalia-deployment-"
  )

  marginalia_git(
    c(
      "worktree", "add", "--detach",
      deployment, "origin/gh-pages"
    ),
    root
  )

  # Remove the temporary worktree when finished

  on.exit({

    try(
      marginalia_git(
        c(
          "worktree", "remove",
          "--force", deployment
        ),
        root
      ),
      silent = TRUE
    )

  }, add = TRUE)

  # Remove the previous generated website
  # ONLY inside the isolated deployment worktree

  marginalia_git(
    c("rm", "-r", "--ignore-unmatch", "--", "."),
    deployment
  )

  # Copy the complete verified bilingual output

  files <- list.files(
    output,
    full.names = TRUE,
    all.files = TRUE,
    no.. = TRUE
  )

  stopifnot(
    all(file.copy(
      files,
      deployment,
      recursive = TRUE
    ))
  )

  # Ensure GitHub Pages bypasses Jekyll

  nojekyll <- file.path(deployment, ".nojekyll")

  if (!file.exists(nojekyll)) {
    stopifnot(file.create(nojekyll))
  }

  # Validate the actual deployment copy

  validate_marginalia(deployment)

  # Confirm that the rendered pages were copied
  # without modification

  pages <- marginalia_expected_pages()

  original_hashes <- tools::md5sum(
    file.path(output, pages)
  )

  deployment_hashes <- tools::md5sum(
    file.path(deployment, pages)
  )

  stopifnot(
    identical(
      unname(original_hashes),
      unname(deployment_hashes)
    )
  )

  message("PASS: Deployment pages match verified build.")

  # Stage and commit the generated website

  marginalia_git(
    c("add", "-A"),
    deployment
  )

  changes <- marginalia_git(
    c("status", "--porcelain"),
    deployment
  )

  if (length(changes) > 0L) {

    marginalia_git(
      c(
        "commit", "-m",
        paste("Publish Marginalia", Sys.Date())
      ),
      deployment
    )

  }

  # Publish without rendering or force-pushing

  marginalia_git(
    c(
      "push", "origin",
      "HEAD:refs/heads/gh-pages"
    ),
    deployment
  )

  # Confirm the remote branch points to our commit

  local_commit <- marginalia_git(
    c("rev-parse", "HEAD"),
    deployment
  )

  remote_commit <- marginalia_git(
    c(
      "ls-remote", "origin",
      "refs/heads/gh-pages"
    ),
    deployment
  )

  stopifnot(
    length(remote_commit) == 1L,
    identical(
      local_commit,
      sub("\\s.*$", "", remote_commit)
    )
  )

  message("PASS: Remote deployment commit verified.")
  message("Marginalia published successfully.")
  message(MARGINALIA_URL)

  invisible(TRUE)
}
