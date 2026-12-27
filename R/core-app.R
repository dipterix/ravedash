session_root <- function(ensure = FALSE) {
  path <- ravepipeline::raveio_getopt("ravedash_session_root", default = NA)
  if (length(path) != 1 || is.na(path) || !is.character(path)) {
    path <- ravepipeline::raveio_getopt("tensor_temp_path", default = NA)
    if (length(path) != 1 || is.na(path) || !is.character(path)) {
      path <- file.path(tempdir(), "rave2-session")
    }
  }

  if ( ensure && !dir.exists(path) ) {
    ravepipeline::dir_create2(path)
  }
  normalizePath(path, mustWork = FALSE)
}

ensure_template <- function(path, use_cache = TRUE) {


  template_path <- file.path(R_user_dir("raveio", "data"), "rave-pipelines")

  if (!use_cache || !dir.exists(template_path)) {
    ravepipeline::pipeline_install_github(
      "rave-ieeg/rave-pipelines",
      to = "default"
    )
  }

  fs <- list.files(template_path, full.names = TRUE, recursive = FALSE)
  ravepipeline::dir_create2(path)
  for (f in fs) {
    file.copy(
      from = f,
      to = path,
      overwrite = TRUE,
      copy.date = TRUE,
      recursive = TRUE
    )
  }
  # remove <path>/modules
  module_path <- file.path(path, "modules")
  if (dir.exists(module_path)) {
    unlink(module_path, recursive = TRUE)
    ravepipeline::dir_create2(module_path)
  }
  module_yaml_path <- file.path(path, "modules.yaml")
  if (file.exists(module_yaml_path)) {
    unlink(module_yaml_path)
  }
  normalizePath(path)
}

resolve_app_root <- function(app_root, ensure = FALSE) {
  if (missing(app_root) || length(app_root) != 1) {
    app_root <- normalizePath(session_root(ensure = ensure), mustWork = FALSE)
  } else {
    app_root <- normalizePath(app_root, mustWork = FALSE)
  }
  app_root
}

# Make sure `session_id` can be used to create a new session: raises an error
# if the ID does not match `SESSION_PATTERN`, or if the session already exists
# under `app_root`; otherwise returns the ID
assert_session_id <- function(session_id, app_root = NULL) {
  if (
    !is.character(session_id) ||
      length(session_id) != 1 ||
      !grepl(SESSION_PATTERN, session_id)
  ) {
    stop(
      "Invalid session ID: it must look like ",
      "\"session-261227-031350-EST-AB12\" (date, time, time zone, and ",
      "four upper-case letters or digits), without characters that are ",
      "illegal in file names, such as \"/\"."
    )
  }

  app_path <- file.path(resolve_app_root(app_root), session_id)
  if (file.exists(app_path)) {
    stop(sprintf("Session [%s] already exists at: %s", session_id, app_path))
  }

  invisible(session_id)
}

#' @name rave-session
#' @title Create, register, list, and remove 'RAVE' sessions
#' @param update logical, whether to update to latest 'RAVE' template
#' @param session,x session identification string, or session object; use
#' \code{list_session} to list all existing sessions
#' @param path,app_root root path to store the sessions; default is the
#' \code{"tensor_temp_path"} in \code{\link[ravepipeline]{raveio_getopt}}
#' @param session_id identification string of the new session; default is
#' \code{NULL}, which generates the string automatically. If specified, the
#' string must look like \code{"session-261227-031350-EST-AB12"} (date, time,
#' time zone, and four upper-case letters or digits), without characters that
#' are illegal in file names, such as \code{"/"}, and must not be used by any
#' existing session under \code{app_root}. The date and time are taken as the
#' creation time of the session, for example, when sorting the sessions
#' @param host host 'IP' address, default is 'localhost'
#' @param port port to listen
#' @param options additional options, including \code{jupyter},
#' \code{jupyter_port}, \code{as_job}, and \code{launch_browser}
#' @param jupyter logical, whether to launch 'jupyter' instances when starting
#' 'RAVE' sessions, or to stop the 'jupyter' instances when shutting down. It
#' requires additional setups to enable 'jupyter' lab; see 'Installation Guide
#' Step 3' in the 'RAVE' wiki page.
#' @param jupyter_port port used by 'jupyter' lab, can be set by
#' \code{'jupyter_port'} option in \code{\link[ravepipeline]{raveio_setopt}}
#' @param as_job whether to launch the application as 'RStudio' job, default is
#' true if 'RStudio' is detected; when running without 'RStudio', this option
#' is always false
#' @param launch_browser whether to launch browser, default is true
#' @param single_session whether to enable single-session mode. Under this
#' mode, closing the main frame will terminate 'RAVE' run-time session,
#' otherwise the 'RAVE' instance will still open in the background
#' @param new whether to create a new session instead of using the most recent
#' one, default is false
#' @param order whether to order the session by date created; choices are
#' \code{'none'} (default), \code{'ascend'}, \code{'descend'}
#' @param keys vector of characters, one or more keys of which the values
#' should be obtained
#' @param default default value if key is missing
#' @param namespace namespace of the option; default is \code{'default'}
#' @param modules selected module ID to launch; used to only show a subset of
#' modules; default is \code{NULL} (select all modules); hidden modules are
#' always selected
#' @param max_lines maximum number of log entries to return; default is 200
#' @param page_title session web page title and logo text; can have length
#' of either one (page title and logo text are the same); or length of two,
#' with page title be the first element and logo text be the second.
#' @param sidebar_open whether to open the side-bar by default; default
#' \code{TRUE} when more than one module is to be displayed
#' @param dry_run whether to dry-run (do not launch) the 'RAVE' session
#' @param ...,.list named list of key-value pairs of session options. The
#' keys must be characters, and values must be simple data types (such as
#' numeric vectors, characters)
#' @param returnValue passed to \code{\link[shiny]{stopApp}}
#' @return
#' \describe{
#' \item{\code{new_session}}{returns a session object with character
#' \code{'session_id'} and a function \code{'launch_session'} to launch the
#' application from this session}
#' \item{\code{use_session}}{returns a session object, the same as
#' \code{new_session} under the condition that corresponding session exists,
#' or raise an error if the session is missing}
#' \item{\code{list_session}}{returns a list of all existing session objects
#' under the session root}
#' \item{\code{remove_session}}{returns a logical whether the corresponding
#' session has been found and removed. Session objects are removed from where
#' they are stored, while identification strings are only searched under the
#' default root path}
#' }
#'
#' @examples
#'
#' if (interactive()) {
#'
#'   sess <- new_session()
#'   sess$launch_session()
#'
#'   all_sessions <- list_session()
#'   print(all_sessions)
#'
#'   # Use existing session
#'   session_id <- all_sessions[[1]]$session_id
#'   sess <- use_session(session_id)
#'   sess$launch_session()
#'
#'   # Remove session
#'   remove_session(session_id)
#'   list_session()
#' }
#'
#' @export
new_session <- function(update = FALSE, app_root = NULL, session_id = NULL) {

  # o <- ravepipeline::pipeline_root()
  # on.exit({
  #   ravepipeline::pipeline_root(o)
  # })

  src_root <- R_user_dir("raveio", "data")
  src_pipeline <- file.path(R_user_dir("raveio", "data"), "pipelines")

  if (!dir.exists(src_pipeline)) {
    stop(
      "No pipeline found. This is often caused by incomplete installation. ",
      "Please make sure your RAVE installation is complete by opening R and ",
      "follow the steps below:\n  * Check if the packages are up-to-date by ",
      "the following command, and update RAVE if needed. \n    ",
      "ravemanager::version_info()\n  * If everything is up-to-date, run\n    ",
      "options(timeout = 3600)\n    ravemanager::finalize_installation()"
    )
  }
  pipelines <- ravepipeline::pipeline_list(root_path = src_pipeline)
  if (!length(pipelines)) {
    stop(
      "No pipeline found. This is often caused by incomplete installation. ",
      "Please make sure your RAVE installation is complete by opening R and ",
      "follow the steps below:\n  * Check if the packages are up-to-date by ",
      "the following command, and update RAVE if needed. \n    ",
      "ravemanager::version_info()\n  * If everything is up-to-date, run\n    ",
      "options(timeout = 3600)\n    ravemanager::finalize_installation()"
    )
  }

  # create a temporary repository
  if (is.null(session_id)) {
    session_id <- paste0(
      strftime(Sys.time(), "session-%y%m%d-%H%M%S-%Z-"),
      toupper(rand_string(4))
    )
  } else {
    assert_session_id(session_id, app_root = app_root)
  }
  app_root <- resolve_app_root(app_root, ensure = TRUE)
  app_path <- file.path(app_root, session_id)

  # ravepipeline::dir_create2(app_path)
  ensure_template(app_path, use_cache = !update)

  pipeline_path <- file.path(app_path, "_pipelines")

  for (pipeline in pipelines) {
    p <- ravepipeline::pipeline_find(pipeline)
    ravepipeline::pipeline_fork(
      src = p, dest = file.path(pipeline_path, pipeline)
    )
  }

  # copy modules
  module_root_path <- file.path(
    R_user_dir("raveio", "data"),
    "shidashi_modules"
  )
  source_path <- file.path(module_root_path, "modules")
  target_path <- file.path(app_path, "modules")
  if (file.exists(target_path)) {
    unlink(target_path, recursive = TRUE)
  }
  file.copy(
    from = source_path, to = app_path,
    recursive = TRUE, copy.date = TRUE
  )

  module_conf <- ravepipeline::load_yaml(file.path(
    module_root_path,
    "modules.yaml"
  ))
  groups <- lapply(module_conf$modules, function(item) {
    if (length(item$group) == 1) {
      order <- c(item$order, 99999L)
      order <- min(order, na.rm = TRUE)
      return(data.frame(
        group = item$group,
        order = order
      ))
    }
  })
  groups <- do.call("rbind", drop_nulls(groups))
  if (length(groups)) {
    groups <- lapply(split(groups, groups$group), function(item) {
      list(
        name = item$group[[1]],
        order = min(item$order),
        open = FALSE
      )
    })
    names(groups) <- sapply(groups, "[[", "name")
  }
  module_conf$groups <- groups

  if (!is.list(module_conf$divider)) {
    module_conf$divider <- list()
  }
  module_conf$divider[["Preprocess"]] <- list(order = 0)
  module_conf$divider[["Built-ins"]] <- list(order = 9.99)
  module_conf$divider[["Add-ons"]] <- list(order = 99.99)

  ravepipeline::save_yaml(
    module_conf,
    file = file.path(app_path, "modules.yaml")
  )
  ravepipeline::save_yaml(
    module_conf,
    file = file.path(app_path, "modules_backup.yaml")
  )
  # file.copy(
  #   from = file.path(module_root_path, "modules.yaml"),
  #   to = file.path(app_path, "modules.yaml"),
  #   overwrite = TRUE, copy.date = TRUE
  # )

  logger(
    "A new RAVE session has been created [session ID: { session_id }]",
    level = "info",
    use_glue = TRUE
  )
  sess <- use_session(session_id, app_root = app_root)
  start_session(
    session = sess,
    as_job = FALSE,
    jupyter = FALSE,
    dry_run = TRUE,
    launch_browser = FALSE,
    app_root = app_root
  )

  sess

}



#' @rdname rave-session
#' @export
use_session <- function(x, ...) {
  UseMethod("use_session")
}

#' @export
use_session.default <- function(x, app_root = NULL, ...) {
  force(x)

  if (
    length(x) != 1 ||
      is.na(x) ||
      !grepl(SESSION_PATTERN, x)
  ) {
    stop("Invalid session ID")
  }

  app_root <- resolve_app_root(app_root)
  app_path <- file.path(app_root, x)
  app_path <- normalizePath(app_path, mustWork = TRUE)

  x <- structure(
    list(
      app_path = app_path,
      session_id = x
    ),
    class = "rave-dash-session"
  )
  x$launch_session <- function(...) {
    launch_session(x, ...)
  }
  x
}

#' @rdname rave-session
#' @export
launch_session <- function(
    x,
    host = "127.0.0.1",
    port = NULL,
    modules = NULL,
    dry_run = FALSE,
    options = list(
      jupyter = TRUE,
      jupyter_port = NULL,
      as_job = TRUE,
      launch_browser = TRUE,
      single_session = FALSE,
      page_title = NULL,
      sidebar_open = TRUE
    )) {
  sess <- use_session(x)

  path_module_config <- file.path(sess$app_path, "modules.yaml")
  path_module_config_backup <- file.path(sess$app_path, "modules_backup.yaml")
  path_comments <- file.path(ravepipeline::raveio_getopt("comment_dir", default = "~/rave_data/comment_dir/"), sess$session_id)

  if (!file.exists(path_module_config_backup)) {
    file.copy(path_module_config, path_module_config_backup)
  }
  if (!dir.exists(path_comments)) {
    dir.create(path_comments, showWarnings = FALSE, recursive = TRUE)
  }
  path_comments <- gsub("[/|\\\\]+", "/", normalizePath(path_comments, winslash = "/"))

  sidebar_open <- options$sidebar_open
  if (length(sidebar_open) != 1) {
    sidebar_open <- NA
  } else {
    sidebar_open <- as.logical(sidebar_open)
  }
  if (length(modules)) {
    if ( inherits(modules, "fastmap2") ) {
      module_config <- modules
    } else {
      module_config <- ravepipeline::load_yaml(path_module_config_backup)
      sel <- modules %in% names(module_config$modules)
      if (!all(sel)) {
        warning(
          "The following modules are not available: ",
          paste(modules[!sel], collapse = ", ")
        )
        modules <- modules[sel]
      }

      module_config$modules <- structure(
        lapply(seq_along(modules), function(ii) {
          module_info <- module_config$modules[[ modules[[ii]] ]]
          module_info$group <- NULL

          if (isTRUE(module_info$hidden)) { return(module_info) }
          module_info$order <- ii
          module_info
        }),
        names = modules
      )
      module_config$`@remove`(c("groups", "divider"))
    }
    ravepipeline::save_yaml(module_config, path_module_config, sorted = TRUE)

    if (!isTRUE(sidebar_open) && length(module_config$modules) == 1) {
      sidebar_open <- FALSE
    }
  } else {
    file.copy( path_module_config_backup, path_module_config, overwrite = TRUE )
  }

  if (!isFALSE(sidebar_open)) {
    sidebar_open <- TRUE
  }

  default_options <- list(
    jupyter = TRUE,
    jupyter_port = NULL,
    as_job = TRUE,
    launch_browser = TRUE,
    single_session = FALSE,
    page_title = NULL
  )

  for (nm in names(options)) {
    default_options[[nm]] <- options[[nm]]
  }

  options <- default_options


  zzz_path <- file.path(sess$app_path, "R", "zzz.R")
  site_config <- ""
  if (!sidebar_open) {
    site_config <- c(site_config, "additional_body_class <- 'sidebar-collapse'")
  }
  if (length(options$page_title)) {
    if (length(options$page_title) == 1) {
      options$page_title <- c(options$page_title, options$page_title)
    }
    site_config <- c(site_config, c(
      "page_title <- function(complete = TRUE) {",
      "  if (complete) {",
      sprintf("    re <- \"%s\"", options$page_title[[1]]),
      "  } else {",
      sprintf("    re <- \"%s\"", options$page_title[[2]]),
      "  }",
      "  re",
      "}"
    ))
  }
  writeLines(site_config, zzz_path)



  jupyter_port <- options$jupyter_port

  if (isTRUE(options$jupyter)) {
    if (length(jupyter_port) == 0) {
      jupyter_port <- ravepipeline::raveio_getopt(
        key = "jupyter_port",
        default = 17284L
      )
    } else {
      jupyter_port <- as.integer(jupyter_port)
      if (!(length(jupyter_port) == 1 && !is.na(jupyter_port) &&
           jupyter_port >= 1024 && jupyter_port <= 65535)) {
        stop(
          "`launch_session`: options$jupyter_port must be an integer ",
          "from 1024-65535."
        )
      }
    }
    jupyter_wd <- ravepipeline::raveio_getopt("data_dir")
    logger("Trying to launch JupyterLab from port [{ jupyter_port }]",
           level = "info", use_glue = TRUE)

    if ( !dry_run ) {
      rpymat::jupyter_check_launch(
        open_browser = FALSE, workdir = jupyter_wd, port = jupyter_port,
        host = host, async = TRUE)
      ravepipeline::save_yaml(
        list(
          host = host,
          port = jupyter_port
        ),
        file = file.path(x$app_path, "jupyter.yaml")
      )
    }

  }
  port <- as.integer(port)
  if (length(port)) {
    if (!(length(port) == 1 && !is.na(port) && port >= 1024 && port <= 65535)) {
      stop("`launch_session`: port must be an integer from 1024-65535.")
    }
  } else {
    port <- NULL
  }

  # Set up configuration file
  profile_path <- file.path(x$app_path, "config.R")
  s <- NULL
  if (file.exists(profile_path)) {
    # make sure of no syntax error
    tryCatch({
      s0 <- readLines(profile_path)
      parse(text = s0)
      s <- trimws(s0)
    }, error = function(e) {
      unlink(profile_path)
      logger("Detected syntax error in `config.R`... Reset succeed.")
    })
  }
  anchors <- c(
    "## <<<< Start: RAVE Global Settings",
    "## >>>> End: RAVE Global Settings"
  )
  start_idx <- which(s %in% anchors[[1]])
  end_idx <- which(s %in% anchors[[2]])

  need_insert <- TRUE
  if (length(start_idx) && length(end_idx)) {
    start_idx <- start_idx[[1]]
    end_idx <- end_idx[[1]]
    if (start_idx < end_idx) {
      need_insert <- FALSE
    }
  }
  if ( need_insert ) {
    s <- c(
      s, anchors[[1]],
      format(bquote(options(
        rave.logger.max_bytes = 52428800,
        rave.logger.max_files = 10
      ))),
      anchors[[2]]
    )
    writeLines(s, con = profile_path)
  }

  pandoc <- ""
  if (package_installed("rmarkdown")) {
    rmarkdown <- asNamespace("rmarkdown")
    pandoc <- rmarkdown$pandoc_exec()
    if (length(pandoc) && !is.na(pandoc[[1]]) && file.exists(pandoc[[1]])) {
      pandoc <- dirname(pandoc[[1]])
    } else {
      pandoc <- ""
    }
  }

  prelaunch_expr <- bquote({
    local({
      if (file.exists(.(profile_path))) {
        source(.(profile_path), local = TRUE)
      }
      # shidashi::template_settings$set(root_path = .(x$app_path))
      shidashi::template_settings$set(root_path = .(x$app_path), comment_path = .(path_comments))
      Sys.setenv(
        "RAVEDASH_SESSION_ID" = .(x$session_id),
        "RSTUDIO_PANDOC" = .(pandoc)
      )
      options("ravedash.single.session" = .(!isFALSE(options$single_session)))
      options("shiny.useragg" = FALSE)
      sess_info <- utils::capture.output({ print(utils::sessionInfo()) })
      ravedash <- asNamespace("ravedash")
      ravepipeline::set_logger_path(
        root_path = .(file.path(x$app_path, "logs")))
      ravepipeline::logger_threshold(
        level = "trace", type = "file")
      ravepipeline::logger(sprintf(
        "Session path: %s",
        ravedash$current_session_path(.(x$app_path))
      ))
      ravepipeline::logger(c(
        "Current session information: ", sess_info, ""
      ), .sep = "\n")
    })
  })
  writeLines(
    format(prelaunch_expr),
    file.path(x$app_path, "prelaunch.R")
  )

  writeLines(c(
    sprintf(
      'shidashi::template_settings$set("root_path" = "%s", "comment_path" = "%s")', 
      x$app_path, path_comments
    ),
    "shidashi::adminlte_ui()"
  ),
  file.path(x$app_path, "ui.R"))

  if ( !dry_run ) {
    shidashi_args <- list(
      root_path = x$app_path,
      port = port,
      host = host,
      launch_browser = options$launch_browser,
      as_job = options$as_job,
      test_mode = isTRUE(options$test_mode)
      # prelaunch_quoted = TRUE,
      # prelaunch = bquote({
      #   local({
      #     if (file.exists(.(profile_path))) {
      #       source(.(profile_path), local = TRUE)
      #     }
      #     Sys.setenv("RAVEDASH_SESSION_ID" = .(x$session_id))
      #     options("ravedash.single.session" = .(!isFALSE(options$single_session)))
      #     options("shiny.useragg" = FALSE)
      #     sess_info <- utils::capture.output({ print(utils::sessionInfo()) })
      #     ravedash <- asNamespace("ravedash")
      #     ravedash$set_logger_path(root_path = .(file.path(x$app_path, "logs")))
      #     ravedash$logger_threshold(level = "trace", type = "file")
      #     ravedash$logger(sprintf("Session path: %s", ravedash$current_session_path(.(x$app_path))))
      #     ravedash$logger(c(
      #       "Current session information: ", sess_info, ""
      #     ), .sep = "\n")
      #   })
      # })
    )
    if ("server_name" %in% names(formals(shidashi::render))) {
      shidashi_args$server_name <- strftime(Sys.time(), "RAVE-server-%y%m%dT%H%M%S")
    }
    
    do.call(shidashi::render, shidashi_args)
  }

}

current_session_path <- local({
  attempts <- 0L
  ravedash_path0 <- NULL
  function(v) {
    if (!missing(v)) {
      ravedash_path0 <<- normalizePath(v, winslash = "/")
      attempts <<- 0L
    }
    root <- ravedash_path0

    if (length(root) != 1 || is.na(root) || !dir.exists(root)) {
      session_id <- Sys.getenv("RAVEDASH_SESSION_ID", unset = "")
      if (
        length(session_id) == 1 &&
        isTRUE(is.character(session_id)) &&
        nchar(session_id) > 0 &&
        attempts < 3L
      ) {
        try({
          sess <- use_session(session_id)
          root <- sess$app_path
        }, silent = TRUE)
        if (length(root) != 1 || is.na(root) || !dir.exists(root)) {
          attempts <<- attempts + 1L
          root <- NULL
        }
      } else {
        root <- NULL
      }

    }

    return(root)
  }
})

report_bugs <- function() {
  sess_path <- current_session_path()
}

#' @title Create a random temporary file path for current session
#' @param persist persist level, choices are \code{'app-session'},
#' \code{'package-cache'}, and \code{'process'}; see 'Details'.
#' 'RAVE' application session, default), \code{'package-cache'} (package-level
#' cache directory)
#' @param check whether to create the temporary directory
#' @param pattern,fileext see \code{\link{tempfile}}
#' @returns A file or a directory path to persist temporary data cache
#' @details R default \code{\link{tempdir}} usually gets removed once the R
#' process ends. This behavior might not meet all the needs for 'RAVE' modules.
#' For example, some data are 'RAVE' session-based, like current or last visited
#' subject, project, or state data (like bookmarks, configurations). This
#' session-based information will be useful when launching the same 'RAVE'
#' instance next time, hence should not be removed when users close R.
#' Other data, such as subject-related, or package-related should last even
#' longer. These types of data may be cache of subject power,
#' package-generated color schemes, often irrelevant from R or 'RAVE' sessions,
#' and can be shared across different 'RAVE' instances.
#'
#' The default scheme is \code{persist='process'}. Under this mode, this
#' function behaves the same as \code{\link{tempfile}}. To store data in 'RAVE'
#' session-based manner, please use \code{persist='app-session'}.
#' The actual path will be inside of 'RAVE' session folder, hence this option
#' is valid only if 'RAVE' instance is running. When
#' 'RAVE' instance is not running, the result falls back to
#' \code{persist='process'}. When \code{persist='process'},
#' To cache larger and session-irrelevant data, use \code{'package-cache'}.
#'
#' The 'RAVE' session and package cache are not cleared even when R process
#' ends. Users need to clean the data by themselves. See
#' \code{\link{remove_session}} or \code{\link{remove_all_sessions}} about
#' removing session-based folders, or
#' \code{\link[ravecore]{clear_cached_files}} to remove package-based cache.
#'
#' @examples
#'
#' temp_dir()
#' temp_dir(persist = "package-cache")
#'
#' @export
temp_file <- function(
    pattern = "file",
    fileext = "",
    persist = c("process", "app-session", "package-cache")) {
  persist <- match.arg(persist)
  tempfile(tmpdir = temp_dir(persist = persist, check = TRUE),
           pattern = pattern, fileext = fileext)
}

#' @rdname temp_file
#' @export
temp_dir <- function(
    check = FALSE,
    persist = c("process", "app-session", "package-cache")) {
  persist <- match.arg(persist)
  if (persist == "app-session") {
    root <- current_session_path()
    if (length(root) == 1) {
      root <- file.path(root, "tmp")
    } else {
      persist <- "process"
    }
  }
  if (persist == "package-cache") {
    root <- file.path(session_root(), "package-cache")
  }
  if (persist == "process") {
    root <- tempdir()
  }
  if (check && !dir.exists(root)) {
    dir.create(root, showWarnings = FALSE, recursive = TRUE)
  }
  root
}

session_config_path <- function(namespace = "default") {
  namespace <- as.character(namespace)
  if (
    length(namespace) != 1 ||
      is.na(namespace) ||
      namespace %in% c("/", ".", "..", "")
  ) {
    namespace <- "default"
  }
  fname <- sprintf("ravedash-session-config-%s.yaml", namespace)
  root <- current_session_path()
  if (length(root) == 1 && !is.na(root) && dir.exists(root)) {
    return(file.path(temp_dir(persist = "app-session"), fname))
  }
  session_id <- Sys.getenv("RAVEDASH_SESSION_ID", unset = "")
  if (isTRUE(is.character(session_id)) && nchar(session_id) > 0) {
    try({
      sess <- use_session(session_id)
      return(file.path(sess$app_path, "tmp", fname))
    }, silent = TRUE)
  }
  return(file.path(temp_dir(persist = "app-session"), fname))
}

#' @rdname rave-session
#' @export
session_getopt <- function(keys, default = NA, namespace = "default") {

  conf_path <- session_config_path(namespace = namespace)

  map <- dipsaus::fastmap2()
  if (file.exists(conf_path)) {
    try(silent = TRUE, expr = {
      ravepipeline::load_yaml(conf_path, map = map)
    })
  }

  if (missing(keys)) {
    return(map)
  }
  if (length(keys) <= 1) {
    return(map$`@get`(keys, missing = default))
  }
  return(map$`@mget`(keys, missing = default))
}

#' @rdname rave-session
#' @export
session_setopt <- function(..., .list = NULL, namespace = "default") {

  conf_path <- session_config_path(namespace = namespace)

  new_map <- c(list(...), .list)

  nms <- names(new_map)

  if (!length(nms)) {
    return(invisible(FALSE))
  }
  nms <- nms[!nms %in% ""]
  if (!length(nms)) {
    return(invisible(FALSE))
  }

  map <- session_getopt(namespace = namespace)
  for (k in nms) {
    map[[k]] <- new_map[[k]]
  }

  tfile <- tempfile()
  on.exit({
    unlink(tfile, force = TRUE)
  })
  ravepipeline::dir_create2(dirname(tfile))
  ravepipeline::save_yaml(map, file = tfile)

  ravepipeline::dir_create2(dirname(conf_path))

  file.copy(from = tfile, to = conf_path, overwrite = TRUE, recursive = FALSE)

  return(invisible(TRUE))
}

#' @export
`use_session.rave-dash-session` <- function(x, ...) {
  x
}

#' @export
`print.rave-dash-session` <- function(x, ...) {
  vname <- substitute(x)
  session_id <- x$session_id
  if (is.list(x) && length(x$app_path) == 1) {
    session_path <- x$app_path
  } else {
    session_path <- file.path(session_root(), session_id)
  }
  cat(sprintf("RAVE session <%s>\n", session_id))
  timestamp <- sub("\\-[a-zA-Z0-9]{4}$", "", session_id)
  timestamp <- strsplit(timestamp, "-")[[1]]
  tz <- paste(timestamp[-c(1, 2, 3)], collapse = "-")
  timestamp <- paste(timestamp[c(2, 3)], collapse = "-")
  timestamp <- strptime(timestamp, "%y%m%d-%H%M%S")
  timestamp <- strftime(timestamp, usetz = FALSE)
  timestamp <- paste(timestamp, tz)

  if (dir.exists(session_path)) {
    cat("  Path:", session_path, "\n")
  } else {
    cat("  Path:", session_path, "(invalid path)\n")
  }
  cat("  Date created:", timestamp, "\n\n")

  vname <- paste(deparse(vname), collapse = "\n")
  cat(sprintf("Please run `%s$launch_session()` to launch the session.\n", vname))

  invisible(x)
}

#' @rdname rave-session
#' @export
remove_session <- function(x) {
  UseMethod("remove_session")
}

#' @export
remove_session.default <- function(x) {
  if (grepl(SESSION_PATTERN, x)) {
    session_path <- file.path(session_root(), x)
    if (dir.exists(session_path)) {
      unlink(session_path, recursive = TRUE)
      return(invisible(TRUE))
    }
  }
  return(invisible(FALSE))
}

#' @export
`remove_session.rave-dash-session` <- function(x) {
  if (grepl(SESSION_PATTERN, x$session_id)) {
    # the session might not be under the default session root
    session_path <- file.path(dirname(x$app_path), x$session_id)
    if (dir.exists(session_path)) {
      unlink(session_path, recursive = TRUE)
      return(invisible(TRUE))
    }
  }
  return(invisible(FALSE))
}

#' @rdname rave-session
#' @export
remove_all_sessions <- function() {
  sess <- list_session()
  for (s in sess) {
    remove_session(s)
  }
  invisible()
}

#' @rdname rave-session
#' @export
list_session <- function(
  path = session_root(),
  order = c("none", "ascend", "descend")
) {
  order <- match.arg(order)

  path <- resolve_app_root(path)
  dirs <- list.dirs(path = path, full.names = FALSE, recursive = FALSE)
  sel <- grepl(SESSION_PATTERN, dirs)
  session_ids <- dirs[sel]
  if (order != "none") {
    timestamps <- sub("\\-[+-]{0,}[^\\-]+\\-[a-zA-Z0-9]{4}$", "", session_ids)
    timestamps <- strptime(timestamps, "session-%y%m%d-%H%M%S")
    order <- order(timestamps, decreasing = order == "descend", na.last = TRUE)
    session_ids <- session_ids[order]
  }
  re <- lapply(session_ids, use_session, app_root = path)
  re
}

#' @rdname rave-session
#' @export
start_session <- function(
    session, new = NA, modules = NULL, page_title = NULL, sidebar_open = TRUE,
    host = "127.0.0.1", port = NULL, jupyter = NA, jupyter_port = NULL,
    as_job = TRUE, launch_browser = TRUE, single_session = FALSE,
    app_root = NULL, dry_run = FALSE) {

  app_root <- resolve_app_root(app_root)

  if (!missing(session) && length(session)) {
    if (isTRUE(new)) {
      stop(
        "`start_session`: Please leave `session` blank or NULL if you want ",
        "to create a new session (new=TRUE)."
      )
    }
    if (!inherits(session, "rave-dash-session")) {
      if (length(session) != 1 || is.na(session) ||
         !grepl(SESSION_PATTERN, session)) {
        stop("`start_session`: Invalid `session`.")
      }
      session <- tryCatch({
        use_session(x = session)
      }, error = function(e) {
        stop(sprintf("`start_session`: Session [%s] cannot be found.", session))
      })
    }
  } else if (isTRUE(new)) {
    session <- new_session(app_root = app_root)
  } else {

    # Try to get template last updated, auto using new template after 30 days
    template_timstamp <- Sys.time() - 2592000
    template_timstamp_path <- file.path(R_user_dir("raveio", "data"), "rave-pipelines", "last_updated.txt")
    if (file.exists(template_timstamp_path)) {
      try(
        silent = TRUE,
        {
          str <- readLines(template_timstamp_path, n = 1, warn = FALSE)
          template_timstamp <- strftime(str, "%Y-%m-%d %H:%M:%S")
        }
      )
    }

    # find existing session (most recent)
    all_sessions <- list_session(order = "descend", path = app_root)
    if (!length(all_sessions)) {
      # start a new session
      session <- new_session(app_root = app_root)
    } else {
      session <- all_sessions[[1]]

      if (is.na(new)) {
        # try to guess
        tryCatch({
          session_created <- strptime(
            substr(session$session_id, start = 9, 21),
            "%y%m%d-%H%M%S"
          )
          if (session_created < template_timstamp) {
            # the session was created prior to update, force new session
            session <- new_session(app_root = app_root)
          }
        }, error = function(e) { NULL })
      }

    }

  }

  if ( dry_run ) {
    rs_available <- FALSE
  } else {
    rs_available <- dipsaus::rs_avail(child_ok = TRUE, shiny_ok = TRUE)
  }

  if (is.na(jupyter)) {
    jupyter <- rs_available
  } else if (isTRUE(jupyter) && !rs_available) {
    # warning("RStudio is not available. Please manually launch Jupyter lab")
    # jupyter <- FALSE
  }
  if (!rs_available) {
    as_job <- FALSE
  }

  if (as_job) {
    job_id <- launch_session(
      x = session,
      host = host,
      port = port,
      modules = modules,
      dry_run = dry_run,
      options = list(
        jupyter = jupyter,
        jupyter_port = jupyter_port,
        as_job = as_job,
        launch_browser = launch_browser,
        single_session = single_session,
        page_title = page_title,
        sidebar_open = sidebar_open
      )
    )
    if (as_job) {
      logger(
        "RAVE application [{session$session_id}] has been launched. Detailed information has been printed out in the `jobs` panel.",
        level = "info",
        use_glue = TRUE,
        .trim = FALSE
      )
    }

    return(invisible(list(
      session = session,
      job_id = job_id
    )))
  } else {
    return(launch_session(
      x = session,
      host = host,
      port = port,
      modules = modules,
      dry_run = dry_run,
      options = list(
        jupyter = jupyter,
        jupyter_port = jupyter_port,
        as_job = as_job,
        launch_browser = launch_browser,
        single_session = single_session,
        page_title = page_title,
        sidebar_open = sidebar_open
      )
    ))
  }
}

#' @rdname rave-session
#' @export
shutdown_session <- function(
    returnValue = invisible(NULL),
    jupyter = TRUE,
    session = shiny::getDefaultReactiveDomain()
) {
  if (!is.null(session)) {
    session$sendCustomMessage("shidashi.shutdown_session", message = list())

    # shutdown jupyter
    if ( jupyter && package_installed("rpymat") ) {
      try({
        jupyter_confpath <- file.path(current_session_path(), "jupyter.yaml")
        if (length(jupyter_confpath) == 1 && !is.na(jupyter_confpath) &&
           file.exists(jupyter_confpath)) {
          jupyter_conf <- ravepipeline::load_yaml(jupyter_confpath)
          unlink(jupyter_confpath)
          if (length(jupyter_conf$port)) {
            port <- as.integer(jupyter_conf$port)
            port <- port[!is.na(port)]
            if (length(port) && port[[1]] > 0) {
              rpymat::jupyter_server_stop(port[[1]])
            }
          }
        }
      })
    }

  }
  shiny::stopApp(returnValue = returnValue)
}


#' @rdname rave-session
#' @export
session_log <- function(x, max_lines = 200, modules = NULL) {
  n <- as.integer(max_lines)
  if (n <= 0) { n <- 5000L }
  if (missing(x) || is.null(x)) {
    x <- list_session(order = "descend")
    if (!length(x)) {
      return(structure(
        character(0L),
        class = "ravedash_session_log_string",
        max_lines = n,
        session_id = NULL
      ))
    }
    x <- x[[1]]
  }
  session <- use_session(x)
  log_dir <- file.path(session$app_path, "logs")
  if (!dir.exists(log_dir)) {
    return(structure(
      character(0L),
      class = "ravedash_session_log_string",
      max_lines = n,
      session_id = session$session_id
    ))
  }
  all_modules <- list.files(
    log_dir,
    pattern = "\\.log",
    all.files = FALSE,
    full.names = FALSE,
    recursive = FALSE,
    include.dirs = FALSE
  )
  modules <- all_modules
  if (length(modules)) {
    modules <- gsub("\\(.log|)$", ".log", x = modules, ignore.case = TRUE)
    modules <- c(modules[modules %in% all_modules], "ravedash.log")
  }
  modules <- unique(modules)
  modules <- modules[file.exists(file.path(log_dir, modules))]
  if (!length(modules)) {
    return(structure(
      character(0L),
      class = "ravedash_session_log_string",
      max_lines = n,
      session_id = session$session_id
    ))
  }
  logs <- lapply(modules, function(module) {
    s <- trimws(readLines(file.path(log_dir, module)))
    if (length(s) > n) {
      s <- s[ -seq_len(length(s) - n) ]
    }
    timestamp <- substring(
      gsub("^(TRACE|DEBUG|INFO|WARN|ERROR|FATAL)[ ]{0, }", "", s), 1, 19)
    timestamp <- strptime(timestamp, format = "%Y-%m-%d %H:%M:%S")
    nas <- deparse_svec( which(is.na(timestamp)), concatenate = FALSE)

    for (ns_idx in nas) {
      idx <- parse_svec(ns_idx)
      if (length(idx)) {
        midx <- idx[[1]]
        if (midx > 1) {
          timestamp[ idx ] <- timestamp[[ midx - 1 ]]
        }
      }
    }
    data.frame(
      time = timestamp,
      string = s
    )
  })
  logs_combined <- do.call("rbind", logs)
  timestamps <- logs_combined$time[!is.na(logs_combined$time)]

  if (length(timestamps) > n) {
    tmp <- timestamps[[ order(timestamps, decreasing = TRUE)[[n]] ]]
    logs <- lapply(logs, function(log) {
      log[log$time >= tmp, ]
    })
    logs_combined <- do.call("rbind", logs)
  }
  return(structure(
    logs_combined$string[order(logs_combined$time, decreasing = FALSE)],
    class = "ravedash_session_log_string",
    max_lines = n,
    session_id = session$session_id
  ))

}

#' @export
print.ravedash_session_log_string <- function(x, ...) {
  x_ <- unclass(x)
  session_id <- attr(x_, "session_id")
  if (is.null(session_id)) {
    cat("<RAVE Module Session Logs> (empty session ID)\n")
    return(invisible(x))
  }
  cat(sprintf("<RAVE Module Session Logs> (%s)\n", session_id))
  cat(x_, sep = "\n")
  cat(sprintf("<Max lines: %s>\n", attr(x_, "max_lines")))
  return(invisible(x))
}
