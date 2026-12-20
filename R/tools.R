# Live R Session Introspection Tools for ellmer --------------------------------

#' Register ConverseR live introspection tools on an ellmer Chat object
#'
#' @description
#' Equips an `ellmer` `Chat` object with safe, read-only introspection tools so
#' the LLM can dynamically inspect your global environment, data frames,
#' statistical models, installed package documentation, and recent console
#' errors without dumping everything into the initial prompt.
#'
#' @param chat An `ellmer` `Chat` object.
#' @returns Invisibly returns the modified `Chat` object.
#' @export
register_converser_tools <- function(chat) {
  if (!inherits(chat, "Chat")) {
    cli_abort("{.arg chat} must be an {.pkg ellmer} {.cls Chat} object.")
  }

  tools <- converser_tools()
  for (tl in tools) {
    chat$register_tool(tl)
  }

  invisible(chat)
}

#' Get the list of ConverseR ellmer tool definitions
#'
#' @returns A list of `ellmer` tool definitions.
#' @export
converser_tools <- function() {
  list(
    ellmer::tool(
      tool_list_env,
      description = "List all objects currently in the user's R Global Environment (.GlobalEnv) along with their class, dimensions/length, and memory size.",
      name = "list_env_objects",
      arguments = list()
    ),
    ellmer::tool(
      tool_inspect_data,
      description = "Inspect a data.frame, tibble, data.table, or object in the user's R Global Environment. Returns column names, types, missing value (NA) counts, factor levels, summary statistics, and sample rows.",
      name = "inspect_data",
      arguments = list(
        name = ellmer::type_string("The exact name of the object in .GlobalEnv to inspect."),
        n_rows = ellmer::type_integer("Number of sample rows to preview (default 5).", required = FALSE)
      )
    ),
    ellmer::tool(
      tool_inspect_model,
      description = "Inspect a fitted statistical or machine learning model or hypothesis test object (e.g., lm, glm, fixest, lmerMod/glmerMod, coxph, lavaan, htest) in the user's R Global Environment. Returns formula, family/link, coefficient table with 95% confidence intervals (broom::tidy), random effects variances, and fit statistics (broom::glance).",
      name = "inspect_model",
      arguments = list(
        name = ellmer::type_string("The exact name of the model or hypothesis test object in .GlobalEnv.")
      )
    ),
    ellmer::tool(
      tool_search_help,
      description = "Read official R documentation (.Rd help file) and function signature for an installed R function or package topic. Use this to verify exact argument names and avoid hallucinating deprecated syntax.",
      name = "search_r_help",
      arguments = list(
        topic = ellmer::type_string("Function or topic name (e.g., 'across' or 'dplyr::across')."),
        pkg = ellmer::type_string("Optional package name (e.g., 'dplyr').", required = FALSE)
      )
    ),
    ellmer::tool(
      tool_last_error,
      description = "Retrieve the most recent R error message and rlang backtrace from the user's R session.",
      name = "get_last_r_error",
      arguments = list()
    )
  )
}

# Tool Implementations ---------------------------------------------------------

tool_list_env <- function() {
  env <- global_env()
  objs <- ls(envir = env, all.names = FALSE)
  if (length(objs) == 0) {
    return("The user's .GlobalEnv is currently empty.")
  }

  info <- vapply(
    objs,
    function(nm) {
      tryCatch(
        {
          x <- get(nm, envir = env)
          cls <- paste(class(x), collapse = "/")
          dims <- if (!is.null(dim(x))) {
            paste0("[", paste(dim(x), collapse = " x "), "]")
          } else {
            paste0("(len=", length(x), ")")
          }
          sprintf("- %s: <%s> %s", nm, cls, dims)
        },
        error = function(e) sprintf("- %s: <uninspectable>", nm)
      )
    },
    character(1)
  )

  paste(c("Objects in .GlobalEnv:", unname(info)), collapse = "\n")
}

tool_inspect_data <- function(name, n_rows = 5L) {
  env <- global_env()
  if (!exists(name, envir = env, inherits = FALSE)) {
    return(sprintf("Object '%s' does not exist in .GlobalEnv.", name))
  }

  x <- get(name, envir = env)
  n_rows <- max(1L, min(as.integer(n_rows %||% 5L), 25L))

  old_dims <- getOption("converser.dims")
  on.exit(options(converser.dims = old_dims), add = TRUE)
  options(converser.dims = c(n_rows, 100L))

  desc <- describe_object(x, name = name)

  if (is.data.frame(x) && ncol(x) <= 30) {
    sum_out <- tryCatch(
      utils::capture.output(print(summary(x))),
      error = function(e) character(0)
    )
    if (length(sum_out) > 0) {
      desc <- c(desc, "", "# Summary Statistics:", paste0("#> ", sum_out))
    }
  }

  paste(desc, collapse = "\n")
}

tool_inspect_model <- function(name) {
  env <- global_env()
  if (!exists(name, envir = env, inherits = FALSE)) {
    return(sprintf("Model object '%s' does not exist in .GlobalEnv.", name))
  }

  x <- get(name, envir = env)
  if (inherits(x, "htest")) {
    desc <- describe_object.htest(x, name = name)
  } else {
    desc <- describe_model_object(x, name = name)
  }

  paste(desc, collapse = "\n")
}

tool_search_help <- function(topic, pkg = NULL) {
  if (grepl("::", topic, fixed = TRUE)) {
    parts <- strsplit(topic, "::", fixed = TRUE)[[1]]
    pkg <- parts[1]
    topic <- parts[2]
  }

  if (!is.null(pkg) && !nzchar(trimws(pkg))) {
    pkg <- NULL
  }

  sig_line <- tryCatch(
    {
      fn <- if (!is.null(pkg)) {
        getExportedValue(pkg, topic)
      } else {
        get(topic, mode = "function")
      }
      paste0("Function Signature: ", topic, "(", paste(names(formals(fn)), collapse = ", "), ")")
    },
    error = function(e) NULL
  )

  help_text <- tryCatch(
    {
      h <- if (!is.null(pkg)) {
        utils::help((topic), package = (pkg), help_type = "text")
      } else {
        utils::help((topic), help_type = "text")
      }

      if (length(h) == 0) {
        return(paste(c(sig_line, sprintf("No help file found for topic '%s'.", topic)), collapse = "\n"))
      }

      rd <- utils:::.getHelpFile(as.character(h[1]))
      txt <- utils::capture.output(tools::Rd2txt(rd, out = stdout(), options = list(underline_titles = FALSE)))
      if (length(txt) > 120) {
        txt <- c(txt[1:120], "... [help file truncated for brevity]")
      }
      paste(txt, collapse = "\n")
    },
    error = function(e) {
      sprintf("Could not read Rd file for '%s': %s", topic, conditionMessage(e))
    }
  )

  paste(c(sig_line, help_text), collapse = "\n\n")
}

tool_last_error <- function() {
  capture_error_context(context = get_safe_editor_context())
}

find_expression_ending_at <- function(contents, end_line, max_lines = 35L) {
  if (is.null(contents) || length(contents) == 0L || is.null(end_line) || is.na(end_line)) {
    return(NULL)
  }
  end_line <- min(as.integer(end_line), length(contents))
  if (end_line < 1L) return(NULL)

  # Skip trailing blank lines or comments if end_line itself is blank/comment
  while (end_line >= 1L && (!nzchar(trimws(contents[end_line])) || grepl("^\\s*#", contents[end_line]))) {
    end_line <- end_line - 1L
  }
  if (end_line < 1L) return(NULL)

  min_line <- max(1L, end_line - max_lines + 1L)
  best_stmt <- NULL

  for (start_line in seq(end_line, min_line, by = -1L)) {
    raw_sub <- paste(contents[start_line:end_line], collapse = "\n")
    p <- tryCatch(parse(text = raw_sub, keep.source = FALSE), error = function(e) NULL)
    if (!is.null(p) && length(p) == 1L) {
      best_stmt <- list(
        start = start_line,
        end = end_line,
        code = paste(contents[start_line:end_line], collapse = "\n")
      )
    } else if (!is.null(best_stmt) && !is.null(p) && length(p) > 1L) {
      break
    }
  }

  if (is.null(best_stmt)) {
    best_stmt <- list(
      start = end_line,
      end = end_line,
      code = contents[end_line]
    )
  }
  best_stmt
}

extract_call_from_errmsg <- function(err_msg) {
  if (is.null(err_msg) || !nzchar(err_msg)) return(NULL)
  m <- regexec("(?s)^\\s*Error in (.*?)\\s*:\\s*(.*)$", err_msg, perl = TRUE)
  matches <- regmatches(err_msg, m)[[1]]
  if (length(matches) >= 2L && nzchar(trimws(matches[2]))) {
    return(trimws(matches[2]))
  }
  NULL
}

is_internal_noise_errmessage <- function(msg) {
  if (is.null(msg) || !nzchar(trimws(msg))) return(TRUE)
  m <- trimws(msg)
  if (grepl("Can't show last error because no error was recorded", m, fixed = TRUE)) return(TRUE)
  if (grepl("should not be called with handlers on the stack", m, fixed = TRUE)) return(TRUE)
  internal_last <- converser_env[["last_internal_errmessage"]]
  if (!is.null(internal_last) && nzchar(internal_last) && identical(m, internal_last)) return(TRUE)
  FALSE
}

snapshot_user_errmessage <- function() {
  raw_err <- trimws(geterrmessage())
  if (!is_internal_noise_errmessage(raw_err)) {
    if (!identical(raw_err, converser_env[["last_real_errmessage"]])) {
      converser_env[["last_real_errmessage"]] <- raw_err
      if (!identical(raw_err, converser_env[["last_error_code_errmessage"]])) {
        converser_env[["last_error_code"]] <- NULL
        converser_env[["last_error_code_errmessage"]] <- NULL
      }
    }
  }
  raw_err
}

record_internal_errmessage <- function(entry_err = "") {
  exit_err <- trimws(geterrmessage())
  if (nzchar(exit_err) && !identical(exit_err, entry_err) && !identical(exit_err, converser_env[["last_real_errmessage"]])) {
    converser_env[["last_internal_errmessage"]] <- exit_err
  }
  invisible(NULL)
}

normalize_err_text <- function(x) {
  if (is.null(x) || length(x) == 0L) return("")
  s <- paste(x, collapse = "\n")
  if (requireNamespace("cli", quietly = TRUE)) {
    s <- tryCatch(cli::ansi_strip(s), error = function(e) s)
  } else {
    s <- gsub("\033\\[[0-9;]*[a-zA-Z]", "", s)
  }
  s <- gsub("[`'\"\u2018\u2019\u201c\u201d]", "", s)
  s <- gsub("\\s+", " ", trimws(s))
  tolower(s)
}

is_rlang_error_current <- function(rlang_err, err_msg) {
  if (is.null(rlang_err)) return(FALSE)
  if (is.null(err_msg) || !nzchar(trimws(err_msg))) return(TRUE)

  clean_err <- err_msg
  clean_err <- sub("(?s)\\nCalls:.*$", "", clean_err, perl = TRUE)
  clean_err <- sub("(?s)\\nRun `rlang::last_trace\\(\\)`.*$", "", clean_err, perl = TRUE)
  body_err <- sub("(?s)^\\s*Error(?:\\s+in\\s+.*?)?\\s*:\\s*", "", clean_err, perl = TRUE)

  norm_body <- normalize_err_text(body_err)
  norm_full <- normalize_err_text(clean_err)
  if (!nzchar(norm_body)) return(TRUE)

  cnd_msg <- tryCatch(conditionMessage(rlang_err), error = function(e) "")
  parent_msg <- tryCatch(
    if (!is.null(rlang_err$parent)) conditionMessage(rlang_err$parent) else "",
    error = function(e) ""
  )
  printed_msg <- tryCatch(
    paste(utils::capture.output(print(rlang_err)), collapse = "\n"),
    error = function(e) ""
  )

  norm_rlang <- normalize_err_text(c(cnd_msg, parent_msg, printed_msg))
  if (!nzchar(norm_rlang)) return(FALSE)

  if (grepl(norm_body, norm_rlang, fixed = TRUE)) return(TRUE)

  rlang_lines <- unlist(strsplit(paste(c(cnd_msg, parent_msg), collapse = "\n"), "\r?\n"))
  rlang_lines <- trimws(gsub("^[!i*xv\u2139\u2716!]+\\s*", "", rlang_lines))
  rlang_lines <- rlang_lines[nchar(rlang_lines) >= 6L]
  for (ln in rlang_lines) {
    norm_ln <- normalize_err_text(ln)
    if (nchar(norm_ln) >= 6L && grepl(norm_ln, norm_full, fixed = TRUE)) {
      return(TRUE)
    }
  }

  FALSE
}

peek_current_rlang_error <- function(err_msg = "") {
  rlang_err <- tryCatch(
    {
      peek_fn <- getFromNamespace("peek_last_error", "rlang")
      peek_fn()
    },
    error = function(e) NULL
  )
  if (is.null(rlang_err)) return(NULL)
  if (!is_rlang_error_current(rlang_err, err_msg)) {
    return(NULL)
  }
  rlang_err
}

is_generic_error_fn <- function(fn_name) {
  if (is.null(fn_name) || !nzchar(trimws(fn_name))) return(TRUE)
  clean_fn <- sub("^.*::+", "", trimws(fn_name))
  clean_fn %in% c(
    "eval", "print", "stop", "try", "tryCatch", "tryCatchList", "tryCatchOne",
    "doTryCatch", "withCallingHandlers", "withVisible", "source", "FUN",
    "do.call", "cli_abort", "abort", ".handleSimpleError", "signalCondition",
    "signal_abort", "eval_tidy", "try_fetch"
  )
}

extract_error_tokens <- function(err_msg) {
  if (is.null(err_msg) || !nzchar(err_msg)) return(character(0))
  # Strip trailing Calls: line before extracting quoted tokens
  msg_main <- sub("(?s)\\nCalls:.*$", "", err_msg, perl = TRUE)
  quoted <- regmatches(msg_main, gregexpr("['\"`][a-zA-Z.][a-zA-Z0-9_.]*['\"`]", msg_main))[[1]]
  if (length(quoted) == 0L) return(character(0))
  clean <- unique(gsub("['\"`]", "", quoted))
  stopwords <- c(
    "r", "x", "y", "z", "n", "in", "fn", "error", "none", "null", "true", "false",
    "na", "data", "env", "predvars", "expr", "value", "object", "call"
  )
  clean[nchar(clean) >= 2L & !(tolower(clean) %in% stopwords)]
}

matches_err_code <- function(code_str, err_msg = "", err_call = NULL, rlang_call = NULL) {
  if (is.null(code_str) || !nzchar(trimws(code_str))) return(FALSE)

  check_call_match <- function(call_str) {
    if (is.null(call_str) || !nzchar(trimws(call_str))) return(FALSE)
    if (grepl(call_str, code_str, fixed = TRUE)) return(TRUE)
    fn_name <- trimws(sub("\\(.*$", "", call_str))
    if (nzchar(fn_name) && !is_generic_error_fn(fn_name)) {
      short_fn <- sub("^.*::+", "", fn_name)
      if (grepl("^[a-zA-Z0-9_.]+$", short_fn)) {
        if (tryCatch(grepl(paste0("\\b", gsub("\\.", "\\\\.", short_fn), "\\b"), code_str), error = function(e) FALSE)) {
          return(TRUE)
        }
      }
      if (grepl(fn_name, code_str, fixed = TRUE)) return(TRUE)
    }
    FALSE
  }

  if (check_call_match(err_call)) return(TRUE)
  if (check_call_match(rlang_call)) return(TRUE)

  tokens <- extract_error_tokens(err_msg)
  if (length(tokens) > 0L) {
    for (tok in tokens) {
      pat <- paste0("(^|[^a-zA-Z0-9_.])", gsub("\\.", "\\\\.", tok), "($|[^a-zA-Z0-9_.])")
      if (tryCatch(grepl(pat, code_str, perl = TRUE), error = function(e) FALSE)) {
        return(TRUE)
      }
    }
  }

  FALSE
}

has_specific_error_clues <- function(err_msg = "", err_call = NULL, rlang_call = NULL) {
  if (!is.null(err_call) && nzchar(trimws(err_call))) {
    fn_name <- trimws(sub("\\(.*$", "", err_call))
    if (!is_generic_error_fn(fn_name)) return(TRUE)
  }
  if (!is.null(rlang_call) && nzchar(trimws(rlang_call))) {
    fn_name <- trimws(sub("\\(.*$", "", rlang_call))
    if (!is_generic_error_fn(fn_name)) return(TRUE)
  }
  if (length(extract_error_tokens(err_msg)) > 0L) {
    return(TRUE)
  }
  last_err_cmd <- converser_env[["last_error_code"]]
  if (!is.null(last_err_cmd) && nzchar(trimws(last_err_cmd))) {
    return(TRUE)
  }
  FALSE
}

find_matching_statement_in_script <- function(contents, err_msg = "", err_call = NULL, rlang_call = NULL) {
  if (is.null(contents) || length(contents) == 0L) return(NULL)
  for (i in seq_along(contents)) {
    ln <- trimws(contents[i])
    if (!nzchar(ln) || grepl("^#", ln) || grepl("^```", ln)) next
    if (matches_err_code(ln, err_msg = err_msg, err_call = err_call, rlang_call = rlang_call)) {
      # Walk forward to end of multiline statement if line ends with operator/pipe/comma/open-paren
      end_i <- i
      while (end_i < length(contents) && grepl("(\\+|\\|>|%>%|,|\\(|<-|=)\\s*$", trimws(contents[end_i]))) {
        end_i <- end_i + 1L
      }
      stmt <- find_expression_ending_at(contents, end_i)
      if (!is.null(stmt) && nzchar(trimws(stmt$code))) {
        return(stmt)
      }
    }
  }
  NULL
}

#' Extract the code line or statement that caused the most recent error
#' @param context Editor context from RStudio.
#' @param err_msg Error message string from `geterrmessage()`.
#' @param rlang_err Optional error object from `rlang::last_error()`.
#' @keywords internal
extract_failing_code <- function(context = NULL, err_msg = "", rlang_err = NULL) {
  err_msg <- trimws(err_msg %||% "")
  if (!is.null(rlang_err) && !is_rlang_error_current(rlang_err, err_msg)) {
    rlang_err <- NULL
  }

  err_call <- extract_call_from_errmsg(err_msg)

  rlang_call <- NULL
  if (!is.null(rlang_err)) {
    rlang_call <- tryCatch({
      c_obj <- rlang_err$call %||% rlang_err$trace$call
      if (!is.null(c_obj)) paste(deparse(c_obj), collapse = "\n") else NULL
    }, error = function(e) NULL)
  }

  # Tier 1: User has an active selection in the editor
  if (!is.null(context) && !is.null(context$selection) && length(context$selection) > 0L) {
    sel_text <- trimws(context$selection[[1]]$text %||% "")
    if (nzchar(sel_text)) {
      fname <- if (!is.null(context$path) && nzchar(context$path)) basename(context$path) else "script"
      r_start <- tryCatch(as.integer(context$selection[[1]]$range$start[["row"]]), error = function(e) NA_integer_)
      r_end <- tryCatch(as.integer(context$selection[[1]]$range$end[["row"]]), error = function(e) NA_integer_)

      source_desc <- if (!is.na(r_start) && !is.na(r_end) && r_start == r_end) {
        sprintf("Line %d of %s (Highlighted Selection)", r_start, fname)
      } else if (!is.na(r_start) && !is.na(r_end)) {
        sprintf("Lines %d-%d of %s (Highlighted Selection)", r_start, r_end, fname)
      } else {
        sprintf("%s (Highlighted Selection)", fname)
      }
      return(list(code = sel_text, source = source_desc, line_start = r_start, line_end = r_end))
    }
  }

  # Tier 2: Editor script around cursor position
  if (!is.null(context) && !is.null(context$contents) && length(context$contents) > 0L) {
    contents <- context$contents
    fname <- if (!is.null(context$path) && nzchar(context$path)) basename(context$path) else "script"
    cursor_row <- tryCatch(as.integer(context$selection[[1]]$range$start[["row"]]), error = function(e) NA_integer_)

    if (!is.na(cursor_row) && cursor_row >= 1L) {
      cand_a <- if (cursor_row > 1L) find_expression_ending_at(contents, cursor_row - 1L) else NULL
      cand_b <- find_expression_ending_at(contents, cursor_row)

      matches_err <- function(cand) {
        if (is.null(cand) || !nzchar(cand$code)) return(FALSE)
        matches_err_code(cand$code, err_msg = err_msg, err_call = err_call, rlang_call = rlang_call)
      }

      chosen <- NULL
      if (!is.null(cand_a) && matches_err(cand_a)) {
        chosen <- cand_a
      } else if (!is.null(cand_b) && matches_err(cand_b)) {
        chosen <- cand_b
      } else if (!has_specific_error_clues(err_msg = err_msg, err_call = err_call, rlang_call = rlang_call)) {
        # Only default to cursor position when the error carries no specific conflicting function/token/console clues
        if (!is.null(cand_a) && nzchar(trimws(cand_a$code))) {
          chosen <- cand_a
        } else if (!is.null(cand_b) && nzchar(trimws(cand_b$code))) {
          chosen <- cand_b
        }
      } else {
        # If there is no console error command recorded, check if another statement in the script matches the error
        last_err_cmd <- tryCatch(converser_env[["last_error_code"]], error = function(e) NULL)
        if (is.null(last_err_cmd) || !nzchar(trimws(last_err_cmd))) {
          chosen <- find_matching_statement_in_script(
            contents,
            err_msg = err_msg,
            err_call = err_call,
            rlang_call = rlang_call
          )
        }
      }

      if (!is.null(chosen)) {
        source_desc <- if (chosen$start == chosen$end) {
          sprintf("Line %d of %s", chosen$start, fname)
        } else {
          sprintf("Lines %d-%d of %s", chosen$start, chosen$end, fname)
        }
        return(list(code = chosen$code, source = source_desc, line_start = chosen$start, line_end = chosen$end))
      }
    }
  }

  # Tier 3: Console expressions & error calls
  last_err_cmd <- tryCatch(converser_env[["last_error_code"]], error = function(e) NULL)
  if (!is.null(last_err_cmd) && nzchar(trimws(last_err_cmd))) {
    cmd_errmsg <- converser_env[["last_error_code_errmessage"]]
    if (is.null(cmd_errmsg) || !nzchar(err_msg) || identical(trimws(cmd_errmsg), err_msg) ||
        matches_err_code(last_err_cmd, err_msg = err_msg, err_call = err_call, rlang_call = rlang_call)) {
      return(list(code = trimws(last_err_cmd), source = "R Console", line_start = NA_integer_, line_end = NA_integer_))
    }
  }

  last_console <- tryCatch(converser_env[["last_console_code"]], error = function(e) NULL)
  if (!is.null(last_console) && nzchar(trimws(last_console))) {
    if (matches_err_code(last_console, err_msg = err_msg, err_call = err_call, rlang_call = rlang_call)) {
      return(list(code = trimws(last_console), source = "R Console", line_start = NA_integer_, line_end = NA_integer_))
    }
  }

  if (!is.null(err_call) && nzchar(trimws(err_call)) && !is_generic_error_fn(sub("\\(.*$", "", err_call))) {
    return(list(code = trimws(err_call), source = "Failed Call", line_start = NA_integer_, line_end = NA_integer_))
  }

  if (!is.null(rlang_call) && nzchar(trimws(rlang_call))) {
    return(list(code = trimws(rlang_call), source = "Failed Call (rlang)", line_start = NA_integer_, line_end = NA_integer_))
  }

  if (!is.null(err_call) && nzchar(trimws(err_call))) {
    return(list(code = trimws(err_call), source = "Failed Call", line_start = NA_integer_, line_end = NA_integer_))
  }

  NULL
}

#' Capture the most recent R error message, failing code, and rlang backtrace
#' @param context Optional editor context (as returned by `get_safe_editor_context()`).
#' @keywords internal
capture_error_context <- function(context = NULL) {
  snapshot_user_errmessage()

  if (is.null(context)) {
    context <- get_safe_editor_context()
  }

  err_msg <- converser_env[["last_real_errmessage"]] %||% ""
  if (is_internal_noise_errmessage(err_msg)) {
    err_msg <- ""
  }

  # Only include rlang_err if it actually corresponds to the most recent error
  # (prevents stale ggplot2/tidyverse rlang::last_error() objects from earlier in
  # the session from overriding newer base-R console errors!)
  rlang_err <- peek_current_rlang_error(err_msg)

  if (!nzchar(err_msg) && is.null(rlang_err) && is.null(converser_env[["last_error_code"]])) {
    return("No recent R error recorded in this session.")
  }

  # Extract failing code line/block
  failing <- extract_failing_code(context = context, err_msg = err_msg, rlang_err = rlang_err)

  res <- character(0)
  if (!is.null(failing) && nzchar(trimws(failing$code))) {
    src_label <- if (nzchar(failing$source %||% "")) sprintf(" [%s]", failing$source) else ""
    res <- c(
      sprintf("Code line/statement that led to the error%s:", src_label),
      "```r",
      failing$code,
      "```",
      ""
    )
  }

  if (nzchar(err_msg)) {
    res <- c(
      res,
      "Last R error message (geterrmessage()):",
      err_msg
    )
  }

  if (!is.null(rlang_err)) {
    bt <- tryCatch(utils::capture.output(print(rlang_err)), error = function(e) character(0))
    if (length(bt) > 0) {
      res <- c(
        res,
        "",
        "Last rlang error / backtrace:",
        bt
      )
    }
  }

  if (length(res) == 0) {
    return("No recent R error recorded in this session.")
  }

  paste(res, collapse = "\n")
}
