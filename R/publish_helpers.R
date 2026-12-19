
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
# 2. Identify language and corresponding page
# --------------------------------------------------

marginalia_language_details <- function(page) {

  french <- startsWith(page, "fr/")

  target_page <- if (french) {
    sub("^fr/", "", page)
  } else {
    paste0("fr/", page)
  }

  list(
    current_label = if (french) "Français" else "English",
    target_label = if (french) "English" else "Français",
    target_lang = if (french) "en" else "fr",
    target_page = target_page,
    target_url = paste0(
      MARGINALIA_URL, "/", target_page
    )
  )
}


# --------------------------------------------------
# 3. Identify the primary navigation list
# --------------------------------------------------

marginalia_navbar <- function(html) {

  xml2::xml_find_first(
    html,
    paste0(
      '//*[@id="quarto-header"]',
      '//ul[contains(concat(" ", ',
      'normalize-space(@class), " "), ',
      '" navbar-nav ")]',
      '[count(.//a[contains(concat(" ", ',
      'normalize-space(@class), " "), ',
      '" nav-link ")]) >= 4]'
    )
  )
}


# --------------------------------------------------
# 4. Inspect language selector structure
# --------------------------------------------------

marginalia_check_selector <- function(html, page) {

  details <- marginalia_language_details(page)

  nav <- marginalia_navbar(html)

  buttons <- xml2::xml_find_all(
    html,
    '//*[@id="languages-button"]'
  )

  menus <- xml2::xml_find_all(
    html,
    '//*[@id="languages-links"]'
  )

  links <- xml2::xml_find_all(
    html,
    '//*[@id="languages-links"]//a'
  )

  if (inherits(nav, "xml_missing") ||
      length(buttons) != 1L ||
      length(menus) != 1L ||
      length(links) != 1L) {

    return(FALSE)
  }

  # The original dropdown is the first navbar item

  first_button <- xml2::xml_find_all(
    nav,
    './li[1]/div/button[@id="languages-button"]'
  )

  first_menu <- xml2::xml_find_all(
    nav,
    './li[1]/div/ul[@id="languages-links"]'
  )

  valid_position <-
    length(first_button) == 1L &&
    length(first_menu) == 1L

  valid_destination <- identical(
    xml2::xml_attr(links[[1]], "href"),
    details$target_url
  )

  valid_labels <-
    identical(
      trimws(xml2::xml_text(buttons[[1]])),
      details$current_label
    ) &&
    identical(
      trimws(xml2::xml_text(links[[1]])),
      details$target_label
    )

  valid_toggle <- identical(
    xml2::xml_attr(buttons[[1]], "data-bs-toggle"),
    "dropdown"
  )

  valid_link_id <- identical(
    xml2::xml_attr(links[[1]], "id"),
    paste0("language-link-", details$target_lang)
  )

  valid_position &&
    valid_destination &&
    valid_labels &&
    valid_toggle &&
    valid_link_id
}


# --------------------------------------------------
# 5. Validate bilingual website output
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

    html <- xml2::read_html(
      path,
      encoding = "UTF-8"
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

    data.frame(
      page = page,
      navigation = length(navigation) >= 4L,
      language_selector =
        marginalia_check_selector(html, page)
    )
  })

  report <- do.call(rbind, report)

  failed <- report[
    !report$navigation |
      !report$language_selector,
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

  message("PASS: Language selector positions are correct.")
  message("PASS: Stylesheets are consistent.")
  message("PASS: Raw reflection files are excluded.")

  invisible(report)
}


# --------------------------------------------------
# 6. Find an original working dropdown
# --------------------------------------------------

marginalia_dropdown_template <- function(
    output_dir = "_site"
) {

  pages <- marginalia_expected_pages()

  for (page in pages) {

    path <- file.path(output_dir, page)

    if (!file.exists(path)) {
      next
    }

    html <- xml2::read_html(
      path,
      encoding = "UTF-8"
    )

    if (!marginalia_check_selector(html, page)) {
      next
    }

    nav <- marginalia_navbar(html)

    item <- xml2::xml_find_first(
      nav,
      "./li[1]"
    )

    message(
      "Language selector template: ",
      page
    )

    return(as.character(item))
  }

  stop(
    "No correctly positioned language selector ",
    "is available to use as a template."
  )
}


# --------------------------------------------------
# 7. Repair missing or misplaced language selectors
# --------------------------------------------------

repair_marginalia_navigation <- function(
    output_dir = "_site"
) {

  pages <- marginalia_expected_pages()

  template <- marginalia_dropdown_template(
    output_dir
  )

  repaired <- character()

  for (page in pages) {

    path <- file.path(output_dir, page)

    if (!file.exists(path)) {
      stop("Missing rendered page: ", path)
    }

    html <- xml2::read_html(
      path,
      encoding = "UTF-8"
    )

    # Leave correct selectors untouched

    if (marginalia_check_selector(html, page)) {
      next
    }

    details <- marginalia_language_details(page)

    if (!file.exists(file.path(
      output_dir,
      details$target_page
    ))) {

      stop(
        "Missing translation: ",
        details$target_page
      )
    }

    nav <- marginalia_navbar(html)

    if (inherits(nav, "xml_missing")) {
      stop("Primary navigation not found: ", page)
    }

    # Locate any existing selector containers

    old_items <- xml2::xml_find_all(
      nav,
      paste0(
        './li[.//*[@id="languages-button"]',
        ' or .//*[@id="languages-links"]',
        ' or .//*[@id="languages-links-parent"]]'
      )
    )

    # Remove previous reconstructed selectors

    if (length(old_items) > 0L) {
      xml2::xml_remove(old_items)
    }

    # Ensure no unexpected selector remains elsewhere

    remaining <- xml2::xml_find_all(
      html,
      paste0(
        '//*[@id="languages-button"',
        ' or @id="languages-links"',
        ' or @id="languages-links-parent"]'
      )
    )

    if (length(remaining) > 0L) {
      stop(
        "Unexpected language selector structure: ",
        page
      )
    }

    # Copy the genuine dropdown structure

    fragment <- xml2::read_html(
      paste0(
        "<html><body><ul>",
        template,
        "</ul></body></html>"
      ),
      encoding = "UTF-8"
    )

    item <- xml2::xml_find_first(
      fragment,
      "//body/ul/li"
    )

    button <- xml2::xml_find_first(
      item,
      './/*[@id="languages-button"]'
    )

    link <- xml2::xml_find_first(
      item,
      './/*[@id="languages-links"]//a'
    )

    # Update the button text without removing its icon

    label <- xml2::xml_find_all(
      button,
      "./text()[normalize-space(.) != '']"
    )

    if (length(label) != 1L) {
      stop("Unexpected template button text.")
    }

    xml2::xml_set_text(
      label[[1]],
      paste0(" ", details$current_label)
    )

    # Update the translated destination

    xml2::xml_set_text(
      link,
      details$target_label
    )

    xml2::xml_set_attr(
      link,
      "href",
      details$target_url
    )

    xml2::xml_set_attr(
      link,
      "id",
      paste0(
        "language-link-",
        details$target_lang
      )
    )

    xml2::xml_set_attr(
      button,
      "aria-expanded",
      "false"
    )

    # Insert as the FIRST navigation item

    xml2::xml_add_child(
      nav,
      item,
      .where = 0L,
      .copy = TRUE
    )

    # Validate before writing the corrected HTML

    if (!marginalia_check_selector(html, page)) {
      stop("Selector repair failed: ", page)
    }

    xml2::write_html(
      html,
      path,
      encoding = "UTF-8"
    )

    repaired <- c(repaired, page)

    message(
      "Corrected language selector: ",
      page
    )
  }

  message(
    "Navigation recovery complete: ",
    length(repaired),
    " pages repaired."
  )

  invisible(repaired)
}


# --------------------------------------------------
# 8. Clean production build with automatic recovery
# --------------------------------------------------

build_marginalia <- function() {

  stopifnot(
    file.exists("_quarto.yml"),
    file.exists("_quarto-en.yml"),
    file.exists("_quarto-fr.yml"),
    file.exists("data/books.csv")
  )

  root <- normalizePath(".")
  output <- file.path(root, "_site")

  backup <- NULL
  build_successful <- FALSE

  # Preserve the previous website temporarily

  if (dir.exists(output)) {

    backup <- tempfile(
      pattern = "marginalia-site-backup-",
      tmpdir = dirname(root)
    )

    if (!file.rename(output, backup)) {
      stop("Unable to preserve the previous build.")
    }

    message("Previous build temporarily preserved.")
  }

  # Clean up or restore the previous website on exit

  on.exit({

    if (build_successful) {

      if (!is.null(backup) && dir.exists(backup)) {

        unlink(
          backup,
          recursive = TRUE
        )

        if (dir.exists(backup)) {

          warning(
            "Temporary backup could not be removed: ",
            backup
          )

        } else {

          message("Temporary build backup removed.")

        }
      }

    } else {

      message("Build unsuccessful.")

      if (!is.null(backup) && dir.exists(backup)) {

        # Remove the incomplete new build

        if (dir.exists(output)) {

          unlink(
            output,
            recursive = TRUE
          )
        }

        # Restore the previous website

        if (!file.exists(output) &&
            file.rename(backup, output)) {

          message("Previous website successfully restored.")

        } else {

          warning(
            "Automatic restoration failed. ",
            "Previous website preserved at: ",
            backup
          )
        }

      } else {

        message("No previous website was available to restore.")

      }
    }

  }, add = TRUE)

  # Render both languages

  babelquarto::render_website(
    project_path = root,
    site_url = MARGINALIA_URL,
    preview = FALSE
  )

  # Correct missing or misplaced dropdowns

  repair_marginalia_navigation()

  # Validate completed output

  validate_marginalia()

  # Mark the build successful only after validation

  build_successful <- TRUE

  message(
    "Production build ready for publication."
  )

  invisible(TRUE)
}

# --------------------------------------------------
# 9. Git command helper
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
# 10. Publish the verified output directly
# --------------------------------------------------

publish_marginalia <- function(save = FALSE) {

  # Repair missing or misplaced language selectors

  repair_marginalia_navigation()

  # Validate immediately before publication

  validate_marginalia()

  if (!save) {

    message(
      "Preview only. Nothing has been published."
    )

    return(invisible(TRUE))
  }

  root <- normalizePath(".")
  output <- normalizePath("_site")

  # Require publication from main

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

  # Create an isolated deployment worktree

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

  # Remove old generated files inside worktree only

  marginalia_git(
    c("rm", "-r", "--ignore-unmatch", "--", "."),
    deployment
  )

  # Copy the complete validated bilingual website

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

  nojekyll <- file.path(
    deployment,
    ".nojekyll"
  )

  if (!file.exists(nojekyll)) {
    stopifnot(file.create(nojekyll))
  }

  # Validate the actual deployment copy

  validate_marginalia(deployment)

  # Verify that rendered pages are unchanged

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

  message(
    "PASS: Deployment pages match verified build."
  )

  # Stage and commit generated website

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

  # Verify the remote deployment commit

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
