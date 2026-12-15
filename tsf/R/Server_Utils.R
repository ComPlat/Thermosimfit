# Send information to golang
# ========================================================================================
send_and_read_info <- function(message) {
  # NOTE: In case it is run on a server the environment variable
  # SERVER_ENV should be defined (Sys.setenv(TEST_ENV = "TRUE"))
  on_server <- Sys.getenv("SERVER_ENV", unset = "FALSE") == "TRUE"
  if (!on_server) {
    return()
  }
  if (length(message) == 0) {
    return()
  }
  con <- socketConnection(
    host = "localhost",
    port = 8080, blocking = TRUE,
    server = FALSE,
    open = "w+b"
  )
  bind <- function(a, b) {
    paste(a, b, collapse = " , ")
  }
  m <- Reduce(bind, as.character(message))
  writeLines(m, con)
  response <- readLines(con, warn = FALSE)
  close(con)
  return(response)
}

# Formating stuff
# ========================================================================================
format_scientific <- function(x) {
  formatC(x, format = "e", digits = 3)
}

extract_iter <- function(s) { # TODO: still needed?
  if (!is.character(s)) {
    return()
  }
  if (length(s) == 0) {
    return()
  }
  a <- strsplit(s, ";")[[1]]
  a <- strsplit(a, "/")[[1]]
  as.numeric(a[[1]])
}

# print intermediate results
# ========================================================================================

print_status <- function(stdcout, model) {
  temp <- strsplit(stdcout, "\n")[[1]]
  if (length(temp) >= 4) {
    temp <- lapply(temp, function(x) {
      x <- gsub('"', "", x)
      x <- gsub("\\[.*?\\] ", "", x)
    })
    temp[[3]] <- strsplit(temp[[3]], " ")[[1]]
    if (temp[[1]] != "") {
      temp <- c(temp[[1]], temp[[2]], c(temp[[3]]), c(temp[[4]]))
    } else {
      temp <- c(temp[[2]], c(temp[[3]]), c(temp[[4]]))
    }
    if (length(temp) == 6) {
      if (model == "ida" || model == "gda") {
        names(temp) <- c("Generation", "Ka(HG)", "I(0)", "I(HD)", "I(D)", "Error")
      } else if (model == "dba_host_const" || model == "dba_dye_const") {
        names(temp) <- c("Generation", "Ka(HD)", "I(0)", "I(HD)", "I(D)", "Error")
      }
      temp <- paste(paste0(names(temp), " = ", temp), collapse = "; ")
    }
    if (length(temp) == 7) {
      if (model == "ida" || model == "gda") {
        names(temp) <- c("", "Generation", "Ka(HG)", "I(0)", "I(HD)", "I(D)", "Error")
      } else if (model == "dba_host_const" || model == "dba_dye_const") {
        names(temp) <- c("", "Generation", "Ka(HD)", "I(0)", "I(HD)", "I(D)", "Error")
      }
      temp <- ifelse(names(temp) != "", paste0(names(temp), " = ", temp), temp)
      temp <- paste(temp, collapse = "; ")
    }
    return(temp)
  } else {
    return("")
  }
}

format_batch_status <- function(stdout, temp) {
  if (length(stdout) != length(temp)) {
    return("")
  }
  for (i in seq_along(stdout)) {
    if (stdout[i] == "") {
      stdout[i] <- temp[i]
    } else if ((stdout[i] != temp[i]) && (temp[i] != "")) {
      stdout[i] <- temp[i]
    }
  }
  return(stdout)
}

# print notification
# ========================================================================================
print_noti <- function(message, type = "warning", duration = 15) {
  if (in_batch()) {
    print(message)
  } else {
    showNotification(
      message,
      duration = duration,
      type = type
    )
  }
}

# require with notificiation
# ========================================================================================
rwn <- function(expr, message, type = "warning", duration = 15) {
  if (!expr) {
    print_noti(
      message,
      duration = duration,
      type = type
    )
  }
  req(expr)
}

# print errors
# ========================================================================================
format_error <- function(e) {
  if (length(e) == 0) {
    return()
  }
  if (nchar(e) == 0) {
    return()
  }
  e <- strsplit(e, "\n")[[1]]
  if (length(e) == 1) {
    return(e)
  }
  e_rest <- lapply(e[2:length(e)], function(x) {
    paste("<br>", x, "</br>")
  })
  e_rest <- Reduce(paste0, e_rest)
  HTML(c(e[[1]], e_rest))
}


print_error <- function(e) {
  if (length(e) == 0) {
    return()
  }
  if (nchar(e) == 0) {
    return()
  }
  showNotification(format_error(e),
    type = "error", duration = 20
  )
}

# helper
# ========================================================================================
convertToNum <- function(expr) {
  res <- sapply(expr, function(x) {
    e <- try(tsf:::getAST(str2lang(x)))
    if (is(e, "ErrorClass")) {
      showNotification(e$message)
      return("Error")
    } else if (inherits(e, "try-error")) {
      showNotification(e)
      return("Error")
    } else {
      return(x)
    }
  })

  res <- sapply(expr, function(x) {
    res <- try(eval(parse(text = x)))
    if (inherits(res, "try-error")) {
      showNotification(res)
      return("Error")
    }
    return(res)
  })
  return(res)
}

convert_all_to_num <- function(what, ...) {
  v <- c(...)
  v <- convertToNum(v)
  if (any("Error" %in% v)) {
    rwn(FALSE, paste0("The ", what, " cannot be converted into a numeric value"))
  }
  return(v)
}

request_cores <- function(n_cores, token) {
  # NOTE: In case it is run on a server the environment variable
  # SERVER_ENV should be defined (Sys.setenv(TEST_ENV = "TRUE"))
  on_server <- Sys.getenv("SERVER_ENV", unset = "FALSE") == "TRUE"
  if (!on_server) {
    return()
  }
  if (!is.null(globalenv()$server)) {
    if (!globalenv()$server) {
      return()
    }
  }
  status <- send_and_read_info(paste0("request: ", token, " :", n_cores))
  if (status == "Exceeded core limit") {
    rwn(
      FALSE,
      "Exceed core limit.
           Please try again later."
    )
  }
  rwn(
    status == "Cores allocated",
    "Could not allocate cores. Please try again later"
  )
}

determine_seed_case <- function(seed, num_rep) {
  if (num_rep > 1 && !is.na(seed)) {
    print_noti("Found number of replications > 1 and a seed was defined.
          Only for the first analysis of each dataset respectivly,
          the seed which will be used.")
  }
  if (is.na(seed)) {
    seed_case <- 1
  } else {
    if (num_rep == 1) {
      seed_case <- 2
    } else if (num_rep > 1) {
      seed_case <- 3
    }
  }
  return(seed_case)
}

# integer stuff
# ========================================================================================
convert_num_to_int <- function(number) {
  if (!is.numeric(number)) {
    return(0L) # default value
  }
  return(as.integer(round(number)))
}

is_integer <- function(x) {
  return(is.numeric(x) && x == round(x))
}

delete_results_modal <- function(confirm_id, title, labels) {
  modalDialog(
    title = title,
    p("The following results will be deleted:"),
    tags$ul(lapply(labels, tags$li)),
    p("Save the results you want to keep before you continue."),
    footer = tagList(
      modalButton("Cancel"),
      actionButton(confirm_id, "Delete results and continue",
        icon = icon("trash"), class = "btn-danger"
      )
    ),
    easyClose = FALSE
  )
}
