
# download course file and unzip it
get_course <- \(url_path, set_path) {
  options(Ncpus = 4)

  # if (require(rsetup)) { remove.packages("rsetup") }

  usethis::use_course(
    url = url_path,
    destdir = set_path
  )
}

# get course from url and activate the project
# set_project <- \(url_path, set_path) {
#
#   # usethis::create_project(dir)
#   rsetup::get_course(url_path, set_path)
#
#   usethis::proj_activate(set_path)
# }


set_project <- \(url_path, set_path) {
  # Check if .Rproj exists, otherwise download course

  options(usethis.quiet = TRUE)

  rsetup::get_course(url_path, set_path)

  # Normalize paths for comparison
  current_path <- normalizePath(here::here(), winslash = "/", mustWork = FALSE)
  target_path  <- normalizePath(set_path, winslash = "/", mustWork = FALSE)

  if (current_path != target_path) {
    # If no project is currently active (blank RStudio), activate in new session
      usethis::proj_activate(set_path)
    } else {
      # Otherwise just switch project in the same session
      usethis::proj_set(set_path, force = TRUE)
    }

}


# helper: get current RStudio project path (NULL if none)
get_active_project <- \() {
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    return(rstudioapi::getActiveProject())
  }
  return(NULL)
}

# main \
set_path <- \() {
  proj <- get_active_project()

  # check if project is active and named "trainingR"
  if (!is.null(proj)) {
    if (basename(proj) %in% c("trainingR", "test25", "trainingr", "training25")) {
      message("✔ Active project detected at: ", proj)
      return(proj)
    }
  }


  # otherwise, ask user
  if (.Platform$OS.type == "windows") {
    chosen <- utils::choose.dir("", caption = "Choose a Suitable Folder")
  } else {
    chosen <- rstudioapi::selectDirectory(
      caption = "Select Directory",
      label = "Select",
      path = ""
    )
  }

  return(chosen)
}

# get_folder <- \(url_path, set_path=rsetup::set_path()) {
#   # Check if .Rproj exists, otherwise download course
#
#   options(usethis.quiet = TRUE)
#   # require(rsetup)
#
#   usethis::use_zip(url_path, set_path, cleanup = TRUE)
#
#   # Normalize paths for comparison
#   current_path <- normalizePath(here::here(), winslash = "/", mustWork = FALSE)
#   target_path  <- normalizePath(set_path, winslash = "/", mustWork = FALSE)
#
#   if (current_path != target_path) {
#     # If no project is currently active (blank RStudio), activate in new session
#     usethis::proj_activate(set_path)
#   } else {
#     # Otherwise just switch project in the same session
#     usethis::proj_set(target_path, force = TRUE)
#   }
#
#   print("Folder is successfully created")
#
# }




tiny_path <- \(linkid){

  paste0("https://tinyurl.com/", linkid)
}


load_url <- \(linkid) {
  # Check if linkid already is a full URL (http or https)
  if (grepl("^https?://", linkid)) { final_url <- linkid
  } else { final_url <- tiny_path(linkid) }

  # Create temporary environment to load into
  env <- new.env()

  # Load data into temporary environment
  load(url(final_url), envir = env)

  # Return all objects as a list
  data <- as.list(env)

  data[[1]]
}

get_data <- \(uid, linkid="3t8jy8a8") {
  # Check if name is already a full URL (http or https)
  if (grepl("^https?://", uid)) {
    # Load directly from the URL into global environment
    load(url(uid), envir = .GlobalEnv)
  } else {
    # Use the training_links approach for short codes/names
    training_links <- load_url(linkid)
    path <- training_links[training_links$uid == uid & !is.na(training_links$uid), 1] |> as.character()
    load(url(path), envir = .GlobalEnv)
  }
}


# load(url("https://tinyurl.com/3t8jy8a8"))


day_folder <- \(uid, linkid="3t8jy8a8"){

  training_links <- load_url(linkid)

  training_links[training_links$uid == uid & !is.na(training_links$uid), 1] |> as.character()

}



get_folder <- function(url_path, set_path = rsetup::set_path()) {
  options(usethis.quiet = TRUE)

  # Check if url_path is not HTTP/HTTPS and apply day_folder if needed
  if (!grepl("^https?://", url_path, ignore.case = TRUE)) {
    url_path <- day_folder(url_path)
  }

  # Download/unpack ZIP into set_path
  usethis::use_zip(url_path, set_path, cleanup = TRUE)

  # Normalize paths for reliable comparison
  target_path  <- normalizePath(set_path, winslash = "/", mustWork = FALSE)

  # Get current active project (NULL if none)
  current_proj <- rstudioapi::getActiveProject()

  if (is.null(current_proj)) {
    # No active project (blank RStudio session) → activate (new session)
    usethis::proj_activate(target_path)
  } else {
    current_path <- normalizePath(current_proj, winslash = "/", mustWork = FALSE)

    if (current_path != target_path) {
      # Different project already open → switch within same session
      usethis::proj_set(target_path, force = TRUE)
    }
    # else: already inside the right project → do nothing
  }

  message("✔ Folder is ready and project set to: ", target_path)
}



change_rprofile <- \() {
  usethis::edit_r_profile()
}

# install tinytex dependency for tinytex pdf
install_pdf <- \() {
  tinytex::install_tinytex(version = "latest")
}


# add local jobs using \
run_jobs <- \(){
  path <- file.choose()

  # path <- "C:\Users\m1s1n\Documents\R\r-course-2021\00_participants\00_getting_started\install_packages.R"
  rstudioapi::jobRunScript(path, importEnv = TRUE)
}
