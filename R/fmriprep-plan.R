# R/fmriprep-plan.R
# FmriprepPlan R6 class implementation

#' FmriprepPlan R6 Class
#'
#' An R6 class providing a fluent API for building fMRIPrep execution plans.
#'
#' @description
#' FmriprepPlan encapsulates all configuration needed to run fMRIPrep,
#' including execution engine (native/Docker/Singularity), paths, arguments,
#' bind mounts, and environment variables.
#'
#' @export
FmriprepPlan <- R6::R6Class(
  "FmriprepPlan",
  public = list(
    #' @field engine List containing engine configuration (type, image, runtime, binary, docker_wrapper)
    engine = NULL,
    #' @field paths List containing paths (bids, out, work)
    paths = NULL,
    #' @field args Named list of fMRIPrep CLI arguments
    args = NULL,
    #' @field binds Character vector of Singularity bind mount specifications
    binds = NULL,
    #' @field env Named list of environment variables for containers
    env = NULL,

    #' @description
    #' Create a new FmriprepPlan object
    #' @return A new FmriprepPlan instance
    initialize = function() {
      d <- fmriprep_defaults()

      self$engine <- d$engine %||% list(type = "singularity", runtime = "apptainer", image = NULL, binary = "fmriprep")
      self$paths <- d$paths %||% list(bids = NULL, out = NULL, work = NULL)
      self$args <- d$args %||% list(notrack = TRUE)
      self$binds <- d$binds %||% character()
      self$env <- d$env %||% list()

      # Normalize defaults if present
      if (!is.null(self$paths$bids)) self$paths$bids <- private$normalize_path(self$paths$bids, what = "bids")
      if (!is.null(self$paths$out)) self$paths$out <- private$normalize_path(self$paths$out, what = "out")
      if (!is.null(self$paths$work)) self$paths$work <- private$normalize_path(self$paths$work, what = "work")

      invisible(self)
    },

    #' @description
    #' Print the plan with status summary
    #' @param ... Ignored
    print = function(...) {
      cat("<FmriprepPlan>\n")
      cat("  engine :", self$engine$type, "\n")
      if (!is.null(self$engine$image)) cat("  image  :", self$engine$image, "\n")
      if (!is.null(self$engine$runtime) && self$engine$type == "singularity") cat("  runtime:", self$engine$runtime, "\n")
      if (!is.null(self$engine$binary) && self$engine$type == "native") cat("  binary :", self$engine$binary, "\n")

      cat("  bids   :", self$paths$bids %||% "<unset>", "\n")
      cat("  out    :", self$paths$out %||% "<unset>", "\n")
      cat("  work   :", self$paths$work %||% "<unset>", "\n")

      cat("  ready  :", if (self$can_render()) "TRUE" else "FALSE", "\n")

      if (!is.null(self$args$nprocs)) cat("  nprocs :", self$args$nprocs, "\n")
      if (!is.null(self$args[["omp-nthreads"]])) cat("  omp    :", self$args[["omp-nthreads"]], "\n")
      if (!is.null(self$args$mem)) cat("  mem_mb :", self$args$mem, "\n")
      if (!is.null(self$args[["output-spaces"]])) cat("  spaces :", paste(self$args[["output-spaces"]], collapse = ", "), "\n")

      st <- self$subject_status()
      if (!is.null(st) && st$total > 0) {
        cat(sprintf("  subjects: %d total | %d completed | %d pending\n",
                    st$total, st$completed, st$pending))
      }

      invisible(self)
    },

    #' @description
    #' Get subject status summary
    #' @return List with total, completed, pending counts and subject vectors
    subject_status = function() {
      subs <- self$args[["participant-label"]]
      if (is.null(subs)) {
        if (!is.null(self$paths$bids) && dir.exists(self$paths$bids)) {
          subs <- tryCatch(self$discover_subjects(), error = function(e) character(0))
        } else {
          subs <- character(0)
        }
      }

      if (length(subs) == 0) {
        return(list(
          total = 0L,
          completed = 0L,
          pending = 0L,
          subjects = character(0),
          completed_vec = logical(0)
        ))
      }

      completed_vec <- if (!is.null(self$paths$out)) {
        vapply(subs, self$is_completed, logical(1))
      } else {
        rep(FALSE, length(subs))
      }

      total <- length(subs)
      completed <- sum(completed_vec)
      pending <- total - completed

      list(
        total = total,
        completed = completed,
        pending = pending,
        subjects = subs,
        completed_vec = completed_vec
      )
    },

    #' @description
    #' Get subject labels
    #' @param batch Auto-discover subjects if TRUE and participant_labels() not set
    #' @param include_completed If FALSE, drop completed subjects (requires out() to be set)
    #' @return Character vector of subject labels (without 'sub-' prefix)
    get_subjects = function(batch = TRUE, include_completed = TRUE) {
      subs <- self$args[["participant-label"]]
      if (is.null(subs) && isTRUE(batch)) subs <- self$discover_subjects()
      if (is.null(subs)) subs <- character(0)
      subs <- unname(as.character(subs))

      if (!isTRUE(include_completed) && !is.null(self$paths$out) && length(subs)) {
        done <- vapply(subs, self$is_completed, logical(1))
        subs <- subs[!done]
      }

      subs
    },

    #' @description
    #' Number of subjects in plan
    #' @param batch Auto-discover subjects if TRUE and participant_labels() not set
    #' @param include_completed If FALSE, drop completed subjects (requires out() to be set)
    #' @return Integer
    n_subjects = function(batch = TRUE, include_completed = TRUE) {
      length(self$get_subjects(batch = batch, include_completed = include_completed))
    },

    #' @description
    #' Non-throwing readiness check for rendering commands
    #' @return TRUE if plan can render commands, otherwise FALSE
    can_render = function() {
      ok <- tryCatch({
        self$assert_ready()
        TRUE
      }, error = function(e) FALSE)
      isTRUE(ok)
    },

    #' @description
    #' Return a compact summary of the plan
    #' @param batch Auto-discover subjects if TRUE and participant_labels() not set
    #' @param include_completed If FALSE, count only pending subjects (requires out() to be set)
    #' @return Named list (invisibly)
    summarize = function(batch = TRUE, include_completed = TRUE) {
      st <- if (isTRUE(batch)) self$subject_status() else list(total = self$n_subjects(batch = FALSE, include_completed = include_completed))
      invisible(list(
        ready = self$can_render(),
        engine = self$engine$type,
        image = self$engine$image %||% NA_character_,
        runtime = self$engine$runtime %||% NA_character_,
        bids = self$paths$bids %||% NA_character_,
        out = self$paths$out %||% NA_character_,
        work = self$paths$work %||% NA_character_,
        subjects_total = st$total %||% NA_integer_,
        subjects_completed = st$completed %||% NA_integer_,
        subjects_pending = st$pending %||% NA_integer_
      ))
    },

    # ---- Fluent path setters ----

    #' @description
    #' Set BIDS input directory
    #' @param path Path to BIDS dataset root
    #' @return self (invisibly)
    bids = function(path) {
      self$paths$bids <- private$normalize_path(path, what = "bids")
      invisible(self)
    },

    #' @description
    #' Set output directory
    #' @param path Path for fMRIPrep derivatives output
    #' @return self (invisibly)
    out = function(path) {
      self$paths$out <- private$normalize_path(path, what = "out")
      invisible(self)
    },

    #' @description
    #' Set work directory (supports \{subject\} template)
    #' @param path Path for fMRIPrep working directory
    #' @return self (invisibly)
    work = function(path) {
      self$paths$work <- private$normalize_path(path, what = "work")
      invisible(self)
    },

    # ---- Engine configuration ----

    #' @description
    #' Configure native (uncontainerized) execution
    #' @param binary Path to fmriprep binary
    #' @return self (invisibly)
    engine_native = function(binary = "fmriprep") {
      self$engine <- list(type = "native", binary = binary, image = NULL,
                          docker_wrapper = NULL, runtime = NULL)
      invisible(self)
    },

    #' @description
    #' Configure Docker execution
    #' @param image Docker image name
    #' @param wrapper_binary Path to fmriprep-docker wrapper
    #' @return self (invisibly)
    engine_docker = function(image = "nipreps/fmriprep:latest", wrapper_binary = "fmriprep-docker") {
      self$engine <- list(type = "docker", image = image, docker_wrapper = wrapper_binary,
                          binary = NULL, runtime = NULL)
      invisible(self)
    },

    #' @description
    #' Configure Singularity/Apptainer execution
    #' @param image Path to .sif image file
    #' @param runtime Runtime to use ('apptainer' or 'singularity')
    #' @return self (invisibly)
    engine_singularity = function(image, runtime = c("apptainer", "singularity")) {
      runtime <- match.arg(runtime)
      self$engine <- list(type = "singularity", image = image, runtime = runtime,
                          binary = NULL, docker_wrapper = NULL)
      invisible(self)
    },

    # ---- fMRIPrep argument setters ----

    #' @description
    #' Set participant labels to process
    #' @param x Character vector of participant labels (without 'sub-' prefix)
    #' @return self (invisibly)
    participant_labels = function(x) {
      x <- as.character(x)
      x <- sub("^sub-", "", x)
      x <- unname(vapply(x, private$validate_subject_label, character(1), context = "participant_labels()"))
      self$args[["participant-label"]] <- x
      invisible(self)
    },

    #' @description
    #' Set session labels to process
    #' @param x Character vector of session labels
    #' @return self (invisibly)
    session_labels = function(x) {
      x <- as.character(x)
      x <- sub("^ses-", "", x)
      x <- unname(vapply(x, private$validate_session_label, character(1), context = "session_labels()"))
      self$args[["session-label"]] <- x
      invisible(self)
    },

    #' @description
    #' Set task ID filter
    #' @param x Task ID string
    #' @return self (invisibly)
    task_id = function(x) {
      x <- private$validate_task_id(x, context = "task_id()")
      self$args[["task-id"]] <- x
      invisible(self)
    },

    #' @description
    #' Set number of processors
    #' @param x Number of processors
    #' @return self (invisibly)
    nprocs = function(x) {
      x <- as.integer(x)
      if (is.na(x) || x < 1L) stop("nprocs(): must be a positive integer.")
      self$args$nprocs <- x
      invisible(self)
    },

    #' @description
    #' Set number of OpenMP threads
    #' @param x Number of threads
    #' @return self (invisibly)
    omp_nthreads = function(x) {
      x <- as.integer(x)
      if (is.na(x) || x < 1L) stop("omp_nthreads(): must be a positive integer.")
      self$args[["omp-nthreads"]] <- x
      invisible(self)
    },

    #' @description
    #' Set memory limit in MB
    #' @param x Memory in MB
    #' @return self (invisibly)
    mem_mb = function(x) {
      x <- as.integer(x)
      if (is.na(x) || x < 1L) stop("mem_mb(): must be a positive integer.")
      self$args$mem <- x
      invisible(self)
    },

    #' @description
    #' Set output spaces
    #' @param x Character vector of output space specifications
    #' @param append If TRUE, append to existing spaces rather than replacing them
    #' @return self (invisibly)
    output_spaces = function(x, append = FALSE) {
      x <- as.character(x)
      if (isTRUE(append) && !is.null(self$args[["output-spaces"]])) {
        x <- unique(c(self$args[["output-spaces"]], x))
      }
      self$args[["output-spaces"]] <- x
      invisible(self)
    },

    #' @description
    #' Set output layout
    #' @param x Layout type ('bids' or 'legacy')
    #' @return self (invisibly)
    output_layout = function(x = c("bids", "legacy")) {
      self$args[["output-layout"]] <- match.arg(x)
      invisible(self)
    },

    #' @description
    #' Set FreeSurfer license file path
    #' @param path Path to license file
    #' @return self (invisibly)
    fs_license = function(path) {
      self$args[["fs-license-file"]] <- private$normalize_path(path, what = "fs-license-file")
      invisible(self)
    },

    #' @description
    #' Set FreeSurfer subjects directory
    #' @param path Path to subjects directory
    #' @return self (invisibly)
    fs_subjects_dir = function(path) {
      self$args[["fs-subjects-dir"]] <- private$normalize_path(path, what = "fs-subjects-dir")
      invisible(self)
    },

    #' @description
    #' Enable/disable BIDS validation skipping
    #' @param on Logical, TRUE to skip validation
    #' @return self (invisibly)
    skip_bids_validation = function(on = TRUE) {
      self$args[["skip_bids_validation"]] <- isTRUE(on)
      invisible(self)
    },

    #' @description
    #' Enable/disable telemetry tracking

    #' @param on Logical, TRUE to disable tracking
    #' @return self (invisibly)
    notrack = function(on = TRUE) {
      self$args$notrack <- isTRUE(on)
      invisible(self)
    },

    #' @description
    #' Set any fMRIPrep CLI flag
    #' @param flag Flag name (with or without '--' prefix)
    #' @param value Flag value (TRUE for boolean flags)
    #' @return self (invisibly)
    set = function(flag, value = TRUE) {
      flag <- sub("^--", "", flag)
      if (!grepl("^[A-Za-z0-9][A-Za-z0-9_-]*$", flag)) {
        stop("set(): invalid flag name: ", flag, " (expected only letters, digits, hyphens, and underscores).")
      }
      self$args[[flag]] <- value
      invisible(self)
    },

    # ---- Container configuration ----

    #' @description
    #' Add a bind mount specification
    #' @param spec Bind specification string (e.g., "/host/path:/container/path")
    #' @return self (invisibly)
    bind = function(spec) {
      spec <- as.character(spec)
      spec <- unname(vapply(spec, private$validate_bind_spec, character(1), context = "bind()"))
      self$binds <- unique(c(self$binds, spec))
      invisible(self)
    },

    #' @description
    #' Set a container environment variable
    #' @param name Variable name
    #' @param value Variable value
    #' @return self (invisibly)
    env_set = function(name, value) {
      if (!nzchar(name)) stop("env_set(): name must be non-empty")
      name <- private$validate_env_name(name)
      self$env[[name]] <- as.character(value)
      invisible(self)
    },

    #' @description
    #' Remove a container environment variable
    #' @param name Variable name
    #' @return self (invisibly)
    env_unset = function(name) {
      name <- private$validate_env_name(name)
      self$env[[name]] <- NULL
      invisible(self)
    },

    #' @description
    #' Configure TemplateFlow offline cache
    #' @param host_path Path to TemplateFlow cache on host
    #' @param container_path Path inside container
    #' @return self (invisibly)
    templateflow_home = function(host_path, container_path = "/home/fmriprep/.cache/templateflow") {
      host_path <- private$normalize_path(host_path, what = "templateflow_home(host_path)")
      self$bind(paste0(host_path, ":", container_path))
      self$env$SINGULARITYENV_TEMPLATEFLOW_HOME <- container_path
      self$env$APPTAINERENV_TEMPLATEFLOW_HOME <- container_path
      invisible(self)
    },

    # ---- Presets ----

    #' @description
    #' Apply HPC preset configuration
    #' @param work_per_subject Add \{subject\} template to work path
    #' @param resource_monitor Enable --resource-monitor flag
    #' @param infer_slurm_cpus Infer nprocs from SLURM_CPUS_PER_TASK
    #' @param bind_templateflow_from_env Bind TEMPLATEFLOW_HOME if set in environment
    #' @param fs_license_from_env Set fs_license from FS_LICENSE env var
    #' @return self (invisibly)
    preset_hpc = function(work_per_subject = TRUE,
                          resource_monitor = TRUE,
                          infer_slurm_cpus = TRUE,
                          bind_templateflow_from_env = TRUE,
                          fs_license_from_env = TRUE) {

      self$notrack(TRUE)

      if (isTRUE(work_per_subject)) {
        if (is.null(self$paths$work)) {
          self$work("work/fmriprep/sub-{subject}")
        } else if (!private$is_template(self$paths$work)) {
          self$work(file.path(self$paths$work, "sub-{subject}"))
        }
      }

      if (isTRUE(resource_monitor)) self$set("resource-monitor", TRUE)

      if (isTRUE(infer_slurm_cpus) && is.null(self$args$nprocs)) {
        slurm_cpus <- Sys.getenv("SLURM_CPUS_PER_TASK", "")
        if (nzchar(slurm_cpus)) {
          n <- suppressWarnings(as.integer(slurm_cpus))
          if (!is.na(n) && n > 0) self$nprocs(n)
        }
      }

      if (isTRUE(bind_templateflow_from_env) && identical(self$engine$type, "singularity")) {
        host_tf <- Sys.getenv("TEMPLATEFLOW_HOME", "")
        if (nzchar(host_tf) && dir.exists(host_tf)) {
          host_tf <- private$normalize_path(host_tf, what = "TEMPLATEFLOW_HOME")
          self$bind(paste0(host_tf, ":/templateflow"))
          self$env$SINGULARITYENV_TEMPLATEFLOW_HOME <- "/templateflow"
          self$env$APPTAINERENV_TEMPLATEFLOW_HOME <- "/templateflow"
        }
      }

      if (isTRUE(fs_license_from_env) && is.null(self$args[["fs-license-file"]])) {
        fs <- Sys.getenv("FS_LICENSE", "")
        if (nzchar(fs) && file.exists(fs)) self$fs_license(fs)
      }

      invisible(self)
    },

    #' @description
    #' Apply reports-only preset
    #' @param skip_bids_validation Skip BIDS validation
    #' @return self (invisibly)
    preset_reports_only = function(skip_bids_validation = TRUE) {
      self$set("reports-only", TRUE)
      if (isTRUE(skip_bids_validation)) self$skip_bids_validation(TRUE)
      invisible(self)
    },

    # ---- Output Space Shortcuts ----

    #' @description
    #' Set volumetric output spaces (MNI152NLin2009cAsym at 2mm)
    #' @param res Resolution string (default "2")
    #' @return self (invisibly)
    spaces_volumetric = function(res = "2", append = TRUE) {
      self$output_spaces(paste0("MNI152NLin2009cAsym:res-", res), append = append)
      invisible(self)
    },

    #' @description
    #' Set surface output spaces (fsaverage and fsLR)
    #' @param fsaverage_den Density for fsaverage (default "10k")
    #' @param fslr_den Density for fsLR (default "32k")
    #' @return self (invisibly)
    spaces_surface = function(fsaverage_den = "10k", fslr_den = "32k", append = TRUE) {
      spaces <- c(
        paste0("fsaverage:den-", fsaverage_den),
        paste0("fsLR:den-", fslr_den)
      )
      self$output_spaces(spaces, append = append)
      invisible(self)
    },

    #' @description
    #' Set native space outputs (T1w and fsnative)
    #' @return self (invisibly)
    spaces_native = function(append = TRUE) {
      self$output_spaces(c("T1w", "fsnative"), append = append)
      invisible(self)
    },

    #' @description
    #' Set comprehensive output spaces (volumetric + surface + native)
    #' @param vol_res Volumetric resolution (default "2")
    #' @param fsaverage_den fsaverage density (default "10k")
    #' @param fslr_den fsLR density (default "32k")
    #' @return self (invisibly)
    spaces_all = function(vol_res = "2", fsaverage_den = "10k", fslr_den = "32k") {
      spaces <- c(
        paste0("MNI152NLin2009cAsym:res-", vol_res),
        "MNI152NLin6Asym:res-2",
        "T1w",
        "fsnative",
        paste0("fsaverage:den-", fsaverage_den),
        paste0("fsLR:den-", fslr_den)
      )
      self$output_spaces(spaces, append = FALSE)
      invisible(self)
    },

    # ---- BIDS validation ----

    #' @description
    #' Perform light BIDS validation
    #' @param strict Throw errors on failures (vs warnings)
    #' @param verbose Print summary
    #' @return data.frame with per-subject validation results (invisibly)
    validate_bids_light = function(strict = TRUE, verbose = TRUE) {
      bd <- self$paths$bids
      if (is.null(bd)) stop("validate_bids_light(): bids() is not set.")
      if (!dir.exists(bd)) stop("validate_bids_light(): bids_dir does not exist: ", bd)

      fail <- function(msg) {
        if (isTRUE(strict)) stop(msg, call. = FALSE)
        warning(msg, call. = FALSE)
        FALSE
      }

      ok <- TRUE

      # Check dataset_description.json
      dd <- file.path(bd, "dataset_description.json")
      if (!file.exists(dd)) {
        ok <- fail(paste0("BIDS sanity check failed: missing dataset_description.json at ", dd))
      } else if (requireNamespace("jsonlite", quietly = TRUE)) {
        parsed <- tryCatch(jsonlite::fromJSON(dd), error = function(e) NULL)
        if (is.null(parsed)) {
          ok <- fail("BIDS sanity check: dataset_description.json exists but could not be parsed as JSON.")
        } else {
          missing_fields <- setdiff(c("Name", "BIDSVersion"), names(parsed))
          if (length(missing_fields) > 0) {
            ok <- fail(paste0(
              "BIDS sanity check: dataset_description.json missing field(s): ",
              paste(missing_fields, collapse = ", ")
            ))
          }
        }
      }

      # Get subjects
      subs <- self$args[["participant-label"]]
      if (is.null(subs)) subs <- self$discover_subjects()
      if (length(subs) == 0) ok <- fail("BIDS sanity check failed: no subjects found (expected sub-*/ at BIDS root).")

      # Check subject directories exist
      missing_subdirs <- subs[!dir.exists(file.path(bd, paste0("sub-", subs)))]
      if (length(missing_subdirs) > 0) {
        ok <- fail(paste0("BIDS sanity check failed: these participant labels do not exist at BIDS root: ",
                          paste(missing_subdirs, collapse = ", ")))
      }

      sep <- "[/\\\\]"
      is_excluded <- function(p) {
        grepl(paste0("(^|", sep, ")(derivatives|sourcedata)(", sep, "|$)"), p)
      }

      anat_only <- isTRUE(self$args[["anat-only"]]) || isTRUE(self$args[["anat_only"]])

      n_t1w <- integer(length(subs))
      n_bold <- integer(length(subs))

      for (i in seq_along(subs)) {
        s <- subs[[i]]
        subdir <- file.path(bd, paste0("sub-", s))

        files_t1 <- list.files(subdir, recursive = TRUE, full.names = TRUE, pattern = "_T1w\\.nii(\\.gz)?$")
        files_t1 <- files_t1[!is_excluded(files_t1)]
        files_t1 <- files_t1[grepl(paste0(sep, "anat", sep), files_t1)]
        n_t1w[[i]] <- length(files_t1)

        if (!anat_only) {
          files_bold <- list.files(subdir, recursive = TRUE, full.names = TRUE, pattern = "_bold\\.nii(\\.gz)?$")
          files_bold <- files_bold[!is_excluded(files_bold)]
          files_bold <- files_bold[grepl(paste0(sep, "func", sep), files_bold)]
          n_bold[[i]] <- length(files_bold)
        } else {
          n_bold[[i]] <- NA_integer_
        }
      }

      missing_t1 <- subs[n_t1w == 0]
      if (length(missing_t1) > 0) {
        ok <- fail(paste0("BIDS sanity check failed: missing T1w for subject(s): ",
                          paste(missing_t1, collapse = ", ")))
      }

      if (!anat_only) {
        missing_bold <- subs[n_bold == 0]
        if (length(missing_bold) > 0) {
          ok <- fail(paste0("BIDS sanity check failed: missing BOLD (func/*_bold) for subject(s): ",
                            paste(missing_bold, collapse = ", ")))
        }
      }

      df <- data.frame(
        subject = subs,
        n_t1w = n_t1w,
        n_bold = n_bold,
        has_t1w = n_t1w > 0,
        has_bold = if (anat_only) NA else (n_bold > 0),
        stringsAsFactors = FALSE
      )

      if (isTRUE(verbose)) {
        cat("BIDS light validation summary:\n")
        cat("  bids_dir:", bd, "\n")
        cat("  subjects:", length(subs), "\n")
        cat("  anat-only:", anat_only, "\n")
        cat("  T1w total:", sum(n_t1w), "\n")
        if (!anat_only) cat("  BOLD total:", sum(n_bold), "\n")
      }

      invisible(df)
    },

    # ---- Discovery and completion ----

    #' @description
    #' Discover subjects from BIDS directory
    #' @return Character vector of subject labels (without 'sub-' prefix)
    discover_subjects = function() {
      bd <- self$paths$bids
      if (is.null(bd)) stop("bids() must be set before discovering subjects.")
      subs <- list.dirs(bd, full.names = FALSE, recursive = FALSE)
      subs <- subs[grepl("^sub-[A-Za-z0-9]+$", subs)]
      subs <- sub("^sub-", "", subs)
      sort(subs)
    },

    #' @description
    #' Discover sessions from BIDS directory
    #' @param subjects Optional character vector of subject labels to search within
    #' @return Character vector of unique session labels (without 'ses-' prefix)
    discover_sessions = function(subjects = NULL) {
      bd <- self$paths$bids
      if (is.null(bd)) stop("bids() must be set before discovering sessions.")

      if (is.null(subjects)) subjects <- self$discover_subjects()
      if (length(subjects) == 0) return(character(0))

      all_sessions <- character(0)
      for (sub in subjects) {
        subdir <- file.path(bd, paste0("sub-", sub))
        if (!dir.exists(subdir)) next
        dirs <- list.dirs(subdir, full.names = FALSE, recursive = FALSE)
        sessions <- dirs[grepl("^ses-[A-Za-z0-9]+$", dirs)]
        sessions <- sub("^ses-", "", sessions)
        all_sessions <- c(all_sessions, sessions)
      }
      sort(unique(all_sessions))
    },

    #' @description
    #' Discover tasks from BIDS directory
    #' @param subjects Optional character vector of subject labels to search within
    #' @return Character vector of unique task IDs
    discover_tasks = function(subjects = NULL) {
      bd <- self$paths$bids
      if (is.null(bd)) stop("bids() must be set before discovering tasks.")

      if (is.null(subjects)) subjects <- self$discover_subjects()
      if (length(subjects) == 0) return(character(0))

      all_tasks <- character(0)
      sep <- "[/\\\\]"
      is_excluded <- function(p) {
        grepl(paste0("(^|", sep, ")(derivatives|sourcedata)(", sep, "|$)"), p)
      }
      for (sub in subjects) {
        subdir <- file.path(bd, paste0("sub-", sub))
        if (!dir.exists(subdir)) next
        files <- list.files(subdir, recursive = TRUE, full.names = TRUE, pattern = "_bold\\.nii(\\.gz)?$")
        files <- files[!is_excluded(files)]
        files <- basename(files)

        files <- files[grepl("(^|_)task-[A-Za-z0-9]+_", files)]
        if (length(files) == 0) next

        tasks <- sub(".*(?:^|_)task-([A-Za-z0-9]+)_.*", "\\1", files, perl = TRUE)
        all_tasks <- c(all_tasks, tasks)
      }
      sort(unique(all_tasks))
    },

    #' @description
    #' Apply combined filters for subjects, sessions, and tasks
    #' @param subjects Character vector of subject labels (optional)
    #' @param sessions Character vector of session labels (optional)
    #' @param tasks Character vector of task IDs (optional)
    #' @param runs Run labels (numeric or character). When set, a small BIDS
    #'   filter file is written and passed via --bids-filter-file.
    #' @return self (invisibly)
    filter = function(subjects = NULL, sessions = NULL, tasks = NULL, runs = NULL) {
      if (!is.null(subjects)) {
        subjects <- unname(vapply(subjects, private$validate_subject_label, character(1),
                                  context = "filter(subjects)"))
        self$args[["participant-label"]] <- subjects
      }
      if (!is.null(sessions)) {
        sessions <- unname(vapply(sessions, private$validate_session_label, character(1),
                                  context = "filter(sessions)"))
        self$args[["session-label"]] <- sessions
      }
      if (!is.null(tasks)) {
        tasks <- unname(vapply(tasks, private$validate_task_id, character(1),
                               context = "filter(tasks)"))
        self$args[["task-id"]] <- tasks
      }
      if (!is.null(runs)) {
        runs <- private$validate_run_label(runs, context = "filter(runs)")

        spec <- list(bold = list(datatype = "func", suffix = "bold", run = runs))
        if (!is.null(sessions)) spec$bold$session <- sessions
        if (!is.null(tasks)) spec$bold$task <- tasks

        filter_path <- private$write_bids_filter_file(spec)
        self$args[["bids-filter-file"]] <- filter_path
      }
      invisible(self)
    },

    #' @description
    #' Check if a subject has been processed
    #' @param sub Subject label (without 'sub-' prefix)
    #' @return Logical
    is_completed = function(sub) {
      out <- self$paths$out
      if (is.null(out)) return(FALSE)

      report1 <- file.path(out, sprintf("sub-%s.html", sub))
      report2 <- file.path(out, "fmriprep", sprintf("sub-%s.html", sub))
      deriv <- file.path(out, sprintf("sub-%s", sub))

      file.exists(report1) || file.exists(report2) || dir.exists(deriv)
    },

    # ---- Command generation ----

    #' @description
    #' Generate a single command (requires exactly one subject)
    #' @return Command string
    command = function() {
      cmds <- self$commands(batch = FALSE)
      if (length(cmds) != 1) stop("command() requires exactly one command. Use commands(batch=TRUE).")
      cmds[[1]]
    },

    #' @description
    #' Generate commands for subjects
    #' @param batch Auto-discover subjects if TRUE
    #' @param skip_completed Skip already-processed subjects
    #' @return Character vector of commands
    commands = function(batch = TRUE, skip_completed = FALSE) {
      subs <- self$args[["participant-label"]]
      if (is.null(subs) && batch) subs <- self$discover_subjects()
      if (is.null(subs)) subs <- character(0)

      if (!batch && length(subs) != 1) {
        stop("Set exactly one participant_labels() or use batch=TRUE.")
      }

      if (skip_completed) subs <- subs[!vapply(subs, self$is_completed, logical(1))]

      vapply(subs, self$render_for_subject, character(1))
    },

    #' @description
    #' Render command for a specific subject
    #' @param sub Subject label
    #' @return Command string
    render_for_subject = function(sub) {
      self$assert_ready()

      sub <- private$validate_subject_label(sub, context = "render_for_subject()")
      work_dir <- private$resolve_work_dir(sub)
      f_args <- private$render_fmriprep_args(sub, work_dir)

      switch(
        self$engine$type,
        native = private$render_native(f_args),
        docker = private$render_docker(f_args, work_dir),
        singularity = private$render_singularity(f_args, work_dir),
        stop("Unknown engine type: ", self$engine$type)
      )
    },

    #' @description
    #' Split subjects into processing waves (useful for cluster quotas)
    #' @param size Number of subjects per wave
    #' @param skip_completed Exclude already-processed subjects
    #' @return List of character vectors, each containing subject labels for one wave
    batch_waves = function(size = 10, skip_completed = TRUE) {
      size <- as.integer(size)
      if (is.na(size) || size < 1L) stop("batch_waves(): size must be a positive integer.")
      subs <- self$get_subjects(batch = TRUE, include_completed = !skip_completed)
      if (length(subs) == 0) return(list())

      n_waves <- ceiling(length(subs) / size)
      waves <- vector("list", n_waves)
      for (i in seq_len(n_waves)) {
        start <- (i - 1) * size + 1
        end <- min(i * size, length(subs))
        waves[[i]] <- subs[start:end]
      }
      names(waves) <- paste0("wave_", seq_len(n_waves))
      waves
    },

    #' @description
    #' Generate manifests for each processing wave
    #' @param path_template Path template with \{wave\} placeholder
    #' @param size Number of subjects per wave
    #' @param skip_completed Exclude already-processed subjects
    #' @param format Output format ("tsv" or "csv")
    #' @param overwrite Overwrite existing files
    #' @return Character vector of written file paths (invisibly)
    write_wave_manifests = function(path_template,
                                    size = 10,
                                    skip_completed = TRUE,
                                    format = c("tsv", "csv"),
                                    overwrite = FALSE) {
      format <- match.arg(format)
      waves <- self$batch_waves(size = size, skip_completed = skip_completed)
      if (length(waves) == 0) {
        message("No subjects to process.")
        return(invisible(character(0)))
      }

      paths <- character(length(waves))
      original_labels <- self$args[["participant-label"]]
      on.exit({
        self$args[["participant-label"]] <- original_labels
      }, add = TRUE)

      for (i in seq_along(waves)) {
        wave_path <- gsub("\\{wave\\}", i, path_template)
        wave_path <- gsub("\\{wave_name\\}", names(waves)[[i]], wave_path)

        self$args[["participant-label"]] <- waves[[i]]

        self$write_manifest(wave_path, format = format, overwrite = overwrite,
                            include_completed = TRUE)

        paths[[i]] <- wave_path
      }

      message(sprintf("Wrote %d wave manifests (%d subjects per wave).", length(waves), size))
      invisible(paths)
    },

    # ---- Manifest generation ----

    #' @description
    #' Generate manifest data frame
    #' @param batch Auto-discover subjects
    #' @param include_completed Include completed subjects
    #' @param include_commands Include rendered commands
    #' @return data.frame with batch information
    manifest = function(batch = TRUE, include_completed = TRUE, include_commands = TRUE) {
      self$assert_ready()

      subs <- self$args[["participant-label"]]
      if (is.null(subs) && batch) subs <- self$discover_subjects()
      if (is.null(subs)) subs <- character(0)

      completed <- vapply(subs, self$is_completed, logical(1))
      if (!include_completed) {
        keep <- !completed
        subs <- subs[keep]
        completed <- completed[keep]
      }

      work_dirs <- vapply(subs, private$resolve_work_dir, character(1))

      cmds <- if (include_commands) {
        vapply(subs, self$render_for_subject, character(1))
      } else {
        rep(NA_character_, length(subs))
      }

      data.frame(
        subject = subs,
        completed = completed,
        engine = rep(self$engine$type, length(subs)),
        image = rep(self$engine$image %||% NA_character_, length(subs)),
        bids_dir = rep(self$paths$bids, length(subs)),
        output_dir = rep(self$paths$out, length(subs)),
        work_dir = work_dirs,
        command = cmds,
        stringsAsFactors = FALSE
      )
    },

    #' @description
    #' Write manifest to file
    #' @param path Output file path
    #' @param format Output format ('tsv', 'csv', or 'json')
    #' @param batch Auto-discover subjects
    #' @param include_completed Include completed subjects
    #' @param include_commands Include rendered commands
    #' @param overwrite Overwrite existing file
    #' @return path (invisibly)
    write_manifest = function(path,
                              format = c("tsv", "csv", "json"),
                              batch = TRUE,
                              include_completed = TRUE,
                              include_commands = TRUE,
                              overwrite = FALSE) {
      format <- match.arg(format)
      if (file.exists(path) && !overwrite) stop("File exists: ", path, " (set overwrite=TRUE)")

      df <- self$manifest(
        batch = batch,
        include_completed = include_completed,
        include_commands = include_commands
      )

      out_dir <- dirname(path)
      if (!dir.exists(out_dir)) {
        stop("Output directory does not exist: ", out_dir, "\nCreate it with: dir.create('", out_dir, "', recursive=TRUE)")
      }
      tmp <- tempfile(pattern = "fmriprepper-manifest-", tmpdir = out_dir, fileext = paste0(".", format))
      on.exit({
        if (file.exists(tmp)) unlink(tmp)
      }, add = TRUE)

      if (format == "tsv") {
        utils::write.table(df, file = tmp, sep = "\t", row.names = FALSE, quote = FALSE)
      } else if (format == "csv") {
        utils::write.csv(df, file = tmp, row.names = FALSE, quote = TRUE)
      } else {
        if (!requireNamespace("jsonlite", quietly = TRUE)) {
          stop("To write JSON, please install jsonlite, or use format='tsv'/'csv'.")
        }
        jsonlite::write_json(df, path = tmp, dataframe = "rows", auto_unbox = TRUE, pretty = TRUE)
      }

      private$atomic_rename_tmp(tmp, path = path, overwrite = overwrite)
    },

    #' @description
    #' Write Slurm array job script
    #' @param path Output script path
    #' @param manifest_path Path to manifest file
    #' @param job_name Slurm job name
    #' @param cpus_per_task CPUs per task
    #' @param mem Memory specification
    #' @param time Time limit
    #' @param partition Slurm partition (optional)
    #' @param log_dir Log directory
    #' @param overwrite Overwrite existing file
    #' @param skip_completed Skip completed subjects in script
    #' @param allow_untrusted_manifest If TRUE, allow symlink and group/other-writable manifests (unsafe)
    #' @param pack If TRUE, each Slurm array task will run multiple subjects
    #'   (manifest rows) within a single allocation, optionally in parallel.
    #' @param subjects_per_job Number of subjects (manifest rows) to process per
    #'   Slurm array task when \code{pack=TRUE}. Default: fill the allocation
    #'   with one wave of parallel subjects.
    #' @param parallel_subjects Number of subjects to run concurrently per Slurm
    #'   array task when \code{pack=TRUE}. Default: floor(cpus_per_task /
    #'   cpus_per_subject).
    #' @param cpus_per_subject CPU cores per subject when \code{pack=TRUE} and
    #'   using \code{launcher="srun"}. Default: plan's \code{nprocs()} value.
    #' @param launcher How to launch concurrent subjects when \code{pack=TRUE}.
    #'   "srun" (default) enforces CPU allocation per subject. "parallel" uses
    #'   GNU parallel (if installed). "background" runs commands in the
    #'   background without Slurm-enforced CPU binding.
    #' @return path (invisibly)
    write_slurm_array = function(path,
                                 manifest_path,
                                 job_name = "fmriprep",
                                 cpus_per_task = 16,
                                 mem = "32G",
                                 time = "24:00:00",
                                 partition = NULL,
                                 log_dir = "logs",
                                 overwrite = FALSE,
                                 skip_completed = TRUE,
                                 allow_untrusted_manifest = FALSE,
                                 pack = FALSE,
                                 subjects_per_job = NULL,
                                 parallel_subjects = NULL,
                                 cpus_per_subject = NULL,
                                 launcher = c("srun", "parallel", "background")) {
      manifest_path_in <- manifest_path
      if (!file.exists(manifest_path_in)) stop("Manifest does not exist: ", manifest_path_in)
      if (dir.exists(manifest_path_in)) stop("Manifest path is a directory: ", manifest_path_in)
      if (!isTRUE(allow_untrusted_manifest)) private$assert_secure_file(manifest_path_in, what = "manifest_path")
      manifest_path <- normalizePath(manifest_path_in, mustWork = FALSE)

      launcher <- match.arg(launcher)

      job_name <- private$validate_slurm_job_name(job_name, what = "job_name")
      log_dir <- private$validate_slurm_log_dir(log_dir, what = "log_dir")
      if (!is.null(partition)) partition <- private$validate_slurm_partition(partition, what = "partition")
      mem <- private$validate_slurm_scalar(mem, what = "mem")
      time <- private$validate_slurm_scalar(time, what = "time")

      cpus_per_task <- as.integer(cpus_per_task)
      if (is.na(cpus_per_task) || cpus_per_task < 1L) stop("cpus_per_task must be a positive integer.")

      n_jobs <- private$slurm_manifest_n_jobs(manifest_path)
      if (!isTRUE(pack)) {
        script <- private$slurm_script_lines(
          manifest_path = manifest_path,
          job_name = job_name,
          cpus_per_task = cpus_per_task,
          mem = mem,
          time = time,
          partition = partition,
          log_dir = log_dir,
          skip_completed = skip_completed
        )
        script <- sub("#SBATCH --array=1-1", paste0("#SBATCH --array=1-", n_jobs), script, fixed = TRUE)
      } else {
        if (is.null(cpus_per_subject)) cpus_per_subject <- self$args$nprocs
        cpus_per_subject <- as.integer(cpus_per_subject)
        if (length(cpus_per_subject) != 1L || is.na(cpus_per_subject) || cpus_per_subject < 1L) {
          stop("pack=TRUE requires cpus_per_subject (set nprocs() on the plan, or pass cpus_per_subject=...).")
        }

        if (is.null(parallel_subjects)) {
          parallel_subjects <- max(1L, as.integer(cpus_per_task %/% cpus_per_subject))
        }
        parallel_subjects <- as.integer(parallel_subjects)
        if (length(parallel_subjects) != 1L || is.na(parallel_subjects) || parallel_subjects < 1L) {
          stop("parallel_subjects must be a positive integer when pack=TRUE.")
        }

        if (is.null(subjects_per_job)) subjects_per_job <- parallel_subjects
        subjects_per_job <- as.integer(subjects_per_job)
        if (length(subjects_per_job) != 1L || is.na(subjects_per_job) || subjects_per_job < 1L) {
          stop("subjects_per_job must be a positive integer when pack=TRUE.")
        }
        if (parallel_subjects > subjects_per_job) {
          stop("parallel_subjects must be <= subjects_per_job.")
        }

        if (identical(launcher, "srun") && parallel_subjects * cpus_per_subject > cpus_per_task) {
          stop(
            "Invalid packing config: parallel_subjects * cpus_per_subject (",
            parallel_subjects, " * ", cpus_per_subject, " = ", parallel_subjects * cpus_per_subject,
            ") exceeds cpus_per_task (", cpus_per_task, ")."
          )
        }

        n_array <- as.integer((n_jobs + subjects_per_job - 1L) %/% subjects_per_job)
        script <- private$slurm_script_lines_packed(
          manifest_path = manifest_path,
          job_name = job_name,
          cpus_per_task = cpus_per_task,
          mem = mem,
          time = time,
          partition = partition,
          log_dir = log_dir,
          skip_completed = skip_completed,
          subjects_per_job = subjects_per_job,
          parallel_subjects = parallel_subjects,
          cpus_per_subject = cpus_per_subject,
          launcher = launcher
        )
        script <- sub("#SBATCH --array=1-1", paste0("#SBATCH --array=1-", n_array), script, fixed = TRUE)
      }

      private$atomic_write_lines(script, path = path, overwrite = overwrite, tmp_prefix = "fmriprepper-slurm-")
      invisible(path)
    },

    # ---- Serialization ----

    #' @description
    #' Serialize plan to list
    #' @return Named list with plan state
    as_list = function() {
      list(
        spec_version = 1L,
        engine = self$engine,
        paths = self$paths,
        args = self$args,
        binds = self$binds,
        env = self$env
      )
    },

    #' @description
    #' Serialize plan to R expression
    #' @return R expression that recreates the plan
    as_call = function() {
      steps <- list()

      steps[[length(steps) + 1]] <- call("<-", as.name("p"), call("fmriprep"))

      et <- self$engine$type %||% "singularity"
      if (identical(et, "singularity") && !is.null(self$engine$image)) {
        steps[[length(steps) + 1]] <- private$call_method("engine_singularity",
                                                          image = self$engine$image,
                                                          runtime = self$engine$runtime %||% "apptainer"
        )
      } else if (identical(et, "docker") && !is.null(self$engine$image)) {
        steps[[length(steps) + 1]] <- private$call_method("engine_docker",
                                                          image = self$engine$image,
                                                          wrapper_binary = self$engine$docker_wrapper %||% "fmriprep-docker"
        )
      } else if (identical(et, "native")) {
        steps[[length(steps) + 1]] <- private$call_method("engine_native",
                                                          binary = self$engine$binary %||% "fmriprep"
        )
      }

      if (!is.null(self$paths$bids)) steps[[length(steps) + 1]] <- private$call_method("bids", self$paths$bids)
      if (!is.null(self$paths$out)) steps[[length(steps) + 1]] <- private$call_method("out", self$paths$out)
      if (!is.null(self$paths$work)) steps[[length(steps) + 1]] <- private$call_method("work", self$paths$work)

      if (!is.null(self$args[["participant-label"]])) steps[[length(steps) + 1]] <- private$call_method("participant_labels", self$args[["participant-label"]])
      if (!is.null(self$args[["session-label"]])) steps[[length(steps) + 1]] <- private$call_method("session_labels", self$args[["session-label"]])
      if (!is.null(self$args[["task-id"]])) steps[[length(steps) + 1]] <- private$call_method("task_id", self$args[["task-id"]])

      if (!is.null(self$args$nprocs)) steps[[length(steps) + 1]] <- private$call_method("nprocs", self$args$nprocs)
      if (!is.null(self$args[["omp-nthreads"]])) steps[[length(steps) + 1]] <- private$call_method("omp_nthreads", self$args[["omp-nthreads"]])
      if (!is.null(self$args$mem)) steps[[length(steps) + 1]] <- private$call_method("mem_mb", self$args$mem)

      if (!is.null(self$args[["output-spaces"]])) steps[[length(steps) + 1]] <- private$call_method("output_spaces", self$args[["output-spaces"]])
      if (!is.null(self$args[["output-layout"]])) steps[[length(steps) + 1]] <- private$call_method("output_layout", self$args[["output-layout"]])

      if (!is.null(self$args[["fs-license-file"]])) steps[[length(steps) + 1]] <- private$call_method("fs_license", self$args[["fs-license-file"]])
      if (!is.null(self$args[["fs-subjects-dir"]])) steps[[length(steps) + 1]] <- private$call_method("fs_subjects_dir", self$args[["fs-subjects-dir"]])

      if (!is.null(self$args$skip_bids_validation)) steps[[length(steps) + 1]] <- private$call_method("skip_bids_validation", self$args$skip_bids_validation)
      if (!is.null(self$args$notrack)) steps[[length(steps) + 1]] <- private$call_method("notrack", self$args$notrack)

      known <- c("participant-label", "session-label", "task-id",
                 "nprocs", "omp-nthreads", "mem",
                 "output-spaces", "output-layout",
                 "fs-license-file", "fs-subjects-dir",
                 "skip_bids_validation", "notrack")
      extra <- setdiff(names(self$args), known)
      for (k in extra) {
        steps[[length(steps) + 1]] <- private$call_method("set", k, self$args[[k]])
      }

      if (length(self$binds)) {
        for (b in self$binds) steps[[length(steps) + 1]] <- private$call_method("bind", b)
      }
      if (length(self$env)) {
        for (nm in names(self$env)) steps[[length(steps) + 1]] <- private$call_method("env_set", nm, self$env[[nm]])
      }

      steps[[length(steps) + 1]] <- as.name("p")

      as.call(c(as.name("{"), steps))
    },

    #' @description
    #' Generate R code string that recreates this plan
    #' @param var Variable name to assign the plan to
    #' @param width Maximum line width for deparse
    #' @param include_library Include library() call
    #' @param package Package name for library() call
    #' @return Character string of R code
    as_code = function(var = "plan",
                       width = 80,
                       include_library = FALSE,
                       package = NULL) {
      if (!nzchar(var)) stop("as_code(): var must be a non-empty string.")

      # Wrap as_call() in local() so 'p' doesn't leak into the global env
      expr <- call("<-", as.name(var), call("local", self$as_call()))

      lines <- deparse(expr, width.cutoff = width)

      if (isTRUE(include_library)) {
        if (is.null(package) || !nzchar(package)) {
          lines <- c("# NOTE: load your package first, e.g. library(<yourpkg>)", lines)
        } else {
          lines <- c(paste0("library(", package, ")"), lines)
        }
      }

      paste(lines, collapse = "\n")
    },

    #' @description
    #' Validate runtime environment
    #' @param strict Throw errors on failures (vs return issues)
    #' @param verbose Print summary
    #' @param check_docker_daemon Check if Docker daemon is running
    #' @return List with ok, engine, errors, warnings, info (invisibly)
    validate_runtime = function(strict = TRUE,
                                verbose = TRUE,
                                check_docker_daemon = FALSE) {
      issues <- list(errors = character(), warnings = character(), info = character())

      add_err  <- function(...) issues$errors   <<- c(issues$errors,   paste0(...))
      add_warn <- function(...) issues$warnings <<- c(issues$warnings, paste0(...))
      add_info <- function(...) issues$info     <<- c(issues$info,     paste0(...))

      et <- self$engine$type %||% "singularity"

      # ---- path checks ----
      if (is.null(self$paths$bids)) {
        add_err("bids() is not set.")
      } else if (!dir.exists(self$paths$bids)) {
        add_err("bids_dir does not exist: ", self$paths$bids)
      }

      if (is.null(self$paths$out)) {
        add_err("out() is not set.")
      } else {
        if (dir.exists(self$paths$out)) {
          if (file.access(self$paths$out, 2) != 0) {
            add_warn("output_dir exists but may not be writable: ", self$paths$out)
          }
        } else {
          if (identical(et, "singularity")) {
            add_err("output_dir does not exist (required for Apptainer/Singularity bind): ", self$paths$out,
                    "\nCreate it with: dir.create('", self$paths$out, "', recursive=TRUE)")
          } else {
            add_warn("output_dir does not exist yet: ", self$paths$out,
                     "\n(Consider creating it to avoid permissions surprises.)")
          }
        }
      }

      # Work dir: may be templated; resolve using a sample subject if possible
      sample_sub <- NULL
      if (!is.null(self$args[["participant-label"]]) && length(self$args[["participant-label"]]) >= 1) {
        sample_sub <- self$args[["participant-label"]][[1]]
      } else if (!is.null(self$paths$bids) && dir.exists(self$paths$bids)) {
        subs <- tryCatch(self$discover_subjects(), error = function(e) character(0))
        if (length(subs) >= 1) sample_sub <- subs[[1]]
      }
      if (is.null(sample_sub)) sample_sub <- "TEST"

      if (is.null(self$paths$work)) {
        add_err("work() is not set (recommended/needed for resume and batching).")
      } else {
        w_resolved <- private$resolve_work_dir(sample_sub)
        if (is.null(w_resolved)) {
          add_err("work() could not be resolved.")
        } else if (dir.exists(w_resolved)) {
          if (file.access(w_resolved, 2) != 0) add_warn("work_dir exists but may not be writable: ", w_resolved)
        } else {
          if (identical(et, "singularity")) {
            add_err("work_dir does not exist (required for Apptainer/Singularity bind): ", w_resolved,
                    "\nCreate it with: dir.create('", w_resolved, "', recursive=TRUE)")
          } else {
            add_warn("work_dir does not exist yet: ", w_resolved,
                     "\n(Docker may create it as root; consider pre-creating it.)")
          }
        }
      }

      # ---- engine checks ----
      if (identical(et, "native")) {
        bin <- self$engine$binary %||% "fmriprep"
        found <- Sys.which(bin)
        if (!nzchar(found)) add_err("Native engine: cannot find binary on PATH: ", bin)
        if (nzchar(found)) add_info("Native engine: fmriprep binary: ", found)

      } else if (identical(et, "docker")) {
        wrapper <- self$engine$docker_wrapper %||% "fmriprep-docker"
        wpath <- Sys.which(wrapper)
        if (!nzchar(wpath)) add_err("Docker engine: cannot find wrapper on PATH: ", wrapper)
        if (nzchar(wpath)) add_info("Docker engine: wrapper: ", wpath)

        dpath <- Sys.which("docker")
        if (!nzchar(dpath)) add_err("Docker engine: cannot find 'docker' on PATH.")
        if (nzchar(dpath)) add_info("Docker engine: docker: ", dpath)

        if (is.null(self$engine$image) || !nzchar(self$engine$image)) {
          add_err("Docker engine: image is not set.")
        } else {
          add_info("Docker engine: image: ", self$engine$image)
        }

        if (isTRUE(check_docker_daemon) && nzchar(dpath)) {
          status <- tryCatch(system2("docker", "info", stdout = FALSE, stderr = FALSE), error = function(e) 999L)
          if (!identical(status, 0L)) {
            msg <- "Docker daemon check failed: `docker info` did not succeed. Is Docker running / do you have permission?"
            if (isTRUE(strict)) add_err(msg) else add_warn(msg)
          } else {
            add_info("Docker daemon check: OK (`docker info` succeeded).")
          }
        }

      } else if (identical(et, "singularity")) {
        runtime <- self$engine$runtime %||% "apptainer"
        rpath <- Sys.which(runtime)
        if (!nzchar(rpath)) add_err("Singularity engine: cannot find runtime on PATH: ", runtime)
        if (nzchar(rpath)) add_info("Singularity engine: runtime: ", rpath)

        img <- self$engine$image
        if (is.null(img) || !nzchar(img)) {
          add_err("Singularity engine: image is not set.")
        } else {
          if (grepl("^[A-Za-z]+://", img)) {
            add_info("Singularity engine: image is a URI (not a local file): ", img)
          } else if (!file.exists(img)) {
            add_err("Singularity engine: image file does not exist: ", img)
          } else {
            add_info("Singularity engine: image file: ", normalizePath(img, mustWork = FALSE))
          }
        }

        # Check bind host paths exist
        if (length(self$binds)) {
          for (b in self$binds) {
            host <- sub(":.*$", "", b)
            host <- path.expand(host)
            host <- private$normalize_path(host, what = "bind host path")
            if (!file.exists(host) && !dir.exists(host)) {
              add_warn("Bind host path does not exist: ", host, "  (from bind spec: ", b, ")")
            }
          }
        }

      } else {
        add_err("Unknown engine type: ", et)
      }

      ok <- length(issues$errors) == 0L

      if (isTRUE(verbose)) {
        cat("Runtime validation:\n")
        cat("  engine:", et, "\n")
        if (length(issues$info)) {
          cat("  info:\n")
          for (m in issues$info) cat("   - ", m, "\n", sep = "")
        }
        if (length(issues$warnings)) {
          cat("  warnings:\n")
          for (m in issues$warnings) cat("   - ", m, "\n", sep = "")
        }
        if (length(issues$errors)) {
          cat("  errors:\n")
          for (m in issues$errors) cat("   - ", m, "\n", sep = "")
        }
        cat("  ok:", ok, "\n")
      }

      if (!ok && isTRUE(strict)) {
        stop(paste(c("Runtime validation failed:", issues$errors), collapse = "\n- "), call. = FALSE)
      }

      invisible(c(list(ok = ok, engine = et), issues))
    },

    # ---- Execution ----

    #' @description
    #' Execute commands
    #' @param batch Process all subjects
    #' @param skip_completed Skip completed subjects
    #' @param parallel Number of parallel processes
    #' @param dry_run Return commands without executing
    #' @return Commands (invisibly)
    run = function(batch = TRUE, skip_completed = TRUE, parallel = 1, dry_run = FALSE) {
      cmds <- self$commands(batch = batch, skip_completed = skip_completed)
      if (dry_run) return(cmds)

      if (!requireNamespace("processx", quietly = TRUE)) {
        stop("To run(), please install processx (or implement your own system2 runner).")
      }

      # NOTE: bash -lc loads login shell so conda/module environments are available.
      # Use bash -c if deterministic execution without user profile is preferred.
      if (parallel <= 1L) {
        for (cmd in cmds) processx::run("bash", c("-lc", cmd), echo = TRUE, error_on_status = TRUE)
      } else {
        if (!requireNamespace("parallel", quietly = TRUE)) stop("parallel package missing.")
        if (.Platform$OS.type == "windows") {
          warning("run(parallel>1): mclapply does not support forking on Windows; running sequentially.",
                  call. = FALSE, immediate. = TRUE)
        }
        parallel::mclapply(cmds, function(cmd) {
          processx::run("bash", c("-lc", cmd), echo = TRUE, error_on_status = TRUE)
        }, mc.cores = parallel)
      }

      invisible(cmds)
    },

    #' @description
    #' Validate plan readiness
    #' @return TRUE (invisibly)
    assert_ready = function() {
      if (is.null(self$paths$bids)) stop("bids() not set")
      if (is.null(self$paths$out)) stop("out() not set")
      if (is.null(self$paths$work)) stop("work() not set (critical for resume)")
      if (self$engine$type %in% c("docker", "singularity") && is.null(self$engine$image)) {
        stop("engine image not set")
      }
      invisible(TRUE)
    },

    # ---- Pre-flight checks ----

    #' @description
    #' Comprehensive dry run: validate everything and show what would happen

    #' @param verbose Print detailed output
    #' @return List with validation results and sample commands (invisibly)
    dry_run = function(verbose = TRUE) {
      results <- list(
        checks = list(),
        ok = TRUE,
        n_subjects = 0L,
        n_pending = 0L,
        sample_command = NULL
      )

      check <- function(name, ok, msg = NULL) {
        results$checks[[name]] <<- list(ok = ok, msg = msg)
        if (!ok) results$ok <<- FALSE
        if (verbose) {
          symbol <- if (ok) "\u2713" else "\u2717"
          cat(sprintf("  %s %s", symbol, name))
          if (!is.null(msg)) cat(sprintf(" (%s)", msg))
          cat("\n")
        }
      }

      if (verbose) cat("Dry Run Validation\n")
      if (verbose) cat(paste(rep("-", 50), collapse = ""), "\n")

      # BIDS directory
      bids_ok <- !is.null(self$paths$bids) && dir.exists(self$paths$bids)
      n_subs <- 0L
      if (bids_ok) {
        subs <- tryCatch(self$discover_subjects(), error = function(e) character(0))
        n_subs <- length(subs)
      }
      check("BIDS directory exists", bids_ok,
            if (bids_ok) sprintf("%d subjects", n_subs) else "not set or missing")

      # Output directory
      out_ok <- !is.null(self$paths$out)
      out_exists <- out_ok && dir.exists(self$paths$out)
      check("Output directory", out_ok,
            if (!out_ok) "not set"
            else if (out_exists) "exists"
            else "will be created")

      # Work directory
      work_ok <- !is.null(self$paths$work)
      check("Work directory", work_ok,
            if (work_ok) self$paths$work else "not set")

      # Engine checks
      et <- self$engine$type %||% "singularity"
      if (et == "singularity") {
        img <- self$engine$image
        img_ok <- !is.null(img) && (grepl("^[A-Za-z]+://", img) || file.exists(img))
        runtime <- self$engine$runtime %||% "apptainer"
        runtime_found <- nzchar(Sys.which(runtime))
        check(sprintf("Singularity image (%s)", runtime), img_ok && runtime_found,
              if (!img_ok) "image not set or missing"
              else if (!runtime_found) sprintf("%s not on PATH", runtime)
              else basename(img))
      } else if (et == "docker") {
        img_ok <- !is.null(self$engine$image) && nzchar(self$engine$image)
        docker_found <- nzchar(Sys.which("docker"))
        check("Docker image", img_ok && docker_found,
              if (!img_ok) "image not set"
              else if (!docker_found) "docker not on PATH"
              else self$engine$image)
      } else if (et == "native") {
        bin <- self$engine$binary %||% "fmriprep"
        bin_found <- nzchar(Sys.which(bin))
        check("fMRIPrep binary", bin_found,
              if (bin_found) Sys.which(bin) else sprintf("%s not on PATH", bin))
      }

      # FreeSurfer license
      fs_license <- self$args[["fs-license-file"]]
      if (!is.null(fs_license)) {
        fs_ok <- file.exists(fs_license)
        check("FreeSurfer license", fs_ok,
              if (fs_ok) "valid" else "file not found")
      }

      # TemplateFlow (check if bound)
      tf_bound <- any(grepl("templateflow|TEMPLATEFLOW", c(self$binds, names(self$env))))
      tf_env <- nzchar(Sys.getenv("TEMPLATEFLOW_HOME", ""))
      if (tf_bound || tf_env) {
        check("TemplateFlow cache", TRUE, "configured")
      }

      # Subject counts
      if (bids_ok && n_subs > 0) {
        results$n_subjects <- n_subs
        st <- self$subject_status()
        results$n_pending <- st$pending

        if (verbose) {
          cat("\n")
          cat(sprintf("Subjects: %d total | %d completed | %d pending\n",
                      st$total, st$completed, st$pending))
        }

        # Generate sample command
        if (results$ok && st$pending > 0) {
          pending_subs <- st$subjects[!st$completed_vec]
          sample_sub <- pending_subs[[1]]
          results$sample_command <- tryCatch(
            self$render_for_subject(sample_sub),
            error = function(e) NULL
          )

          if (verbose && !is.null(results$sample_command)) {
            cat("\nSample command (first pending subject):\n")
            cmd_display <- results$sample_command
            if (nchar(cmd_display) > 200) {
              cmd_display <- paste0(substr(cmd_display, 1, 200), "...")
            }
            cat(cmd_display, "\n")
          }
        }
      }

      if (verbose) {
        cat("\n")
        if (results$ok) {
          cat("Ready to run!\n")
        } else {
          cat("Issues found. Fix errors before running.\n")
        }
      }

      invisible(results)
    },

    #' @description
    #' Estimate recommended resources based on dataset characteristics
    #' @param verbose Print recommendations
    #' @return List with resource recommendations (invisibly)
    estimate_resources = function(verbose = TRUE) {
      bd <- self$paths$bids
      if (is.null(bd) || !dir.exists(bd)) {
        stop("estimate_resources(): bids() must be set to an existing directory.")
      }

      subs <- self$discover_subjects()
      if (length(subs) == 0) {
        stop("estimate_resources(): no subjects found in BIDS directory.")
      }

      # Analyze dataset characteristics
      n_subjects <- length(subs)
      sessions <- self$discover_sessions(subs[1:min(3, length(subs))])
      tasks <- self$discover_tasks(subs[1:min(3, length(subs))])

      # Count runs for first few subjects
      n_runs_sample <- 0L
      for (sub in subs[1:min(3, length(subs))]) {
        subdir <- file.path(bd, paste0("sub-", sub))
        if (dir.exists(subdir)) {
          bolds <- list.files(subdir, recursive = TRUE, pattern = "_bold\\.nii(\\.gz)?$")
          n_runs_sample <- n_runs_sample + length(bolds)
        }
      }
      avg_runs <- if (length(subs) >= 3) n_runs_sample / 3 else n_runs_sample / length(subs)

      # Base recommendations (conservative)
      rec_nprocs <- 8L
      rec_omp <- 4L
      rec_mem_mb <- 16000L
      rec_time <- "12:00:00"

      # Adjust based on runs

      if (avg_runs > 4) {
        rec_nprocs <- 16L
        rec_omp <- 8L
        rec_mem_mb <- 32000L
        rec_time <- "24:00:00"
      }
      if (avg_runs > 8) {
        rec_mem_mb <- 48000L
        rec_time <- "36:00:00"
      }

      # Multi-session datasets need more resources
      if (length(sessions) > 1) {
        rec_mem_mb <- as.integer(rec_mem_mb * 1.25)
        rec_time <- "36:00:00"
      }

      results <- list(
        n_subjects = n_subjects,
        n_sessions = length(sessions),
        n_tasks = length(tasks),
        avg_runs_per_subject = round(avg_runs, 1),
        recommendations = list(
          nprocs = rec_nprocs,
          omp_nthreads = rec_omp,
          mem_mb = rec_mem_mb,
          time = rec_time
        )
      )

      if (verbose) {
        cat("Dataset Analysis\n")
        cat(paste(rep("-", 50), collapse = ""), "\n")
        cat(sprintf("  Subjects: %d\n", n_subjects))
        cat(sprintf("  Sessions: %d (%s)\n", length(sessions),
                    if (length(sessions) > 0) paste(sessions, collapse = ", ") else "none"))
        cat(sprintf("  Tasks: %d (%s)\n", length(tasks),
                    if (length(tasks) > 0) paste(tasks, collapse = ", ") else "none"))
        cat(sprintf("  Avg runs/subject: %.1f\n", avg_runs))
        cat("\n")
        cat("Recommended Resources\n")
        cat(paste(rep("-", 50), collapse = ""), "\n")
        cat(sprintf("  nprocs: %d\n", rec_nprocs))
        cat(sprintf("  omp_nthreads: %d\n", rec_omp))
        cat(sprintf("  mem_mb: %d (%.1f GB)\n", rec_mem_mb, rec_mem_mb / 1000))
        cat(sprintf("  time: %s\n", rec_time))
        cat("\n")
        cat("Apply with:\n")
        cat(sprintf("  plan$nprocs(%d)$omp_nthreads(%d)$mem_mb(%d)\n",
                    rec_nprocs, rec_omp, rec_mem_mb))
      }

      invisible(results)
    },

    # ---- Configuration profiles ----

    #' @description
    #' Save current configuration as a reusable profile
    #' @param name Profile name
    #' @param path Directory to save profile (default: ~/.fmriprepper/profiles/)
    #' @param overwrite Overwrite existing profile
    #' @return Path to saved profile (invisibly)
    save_profile = function(name, path = NULL, overwrite = FALSE) {
      if (!nzchar(name)) stop("save_profile(): name must be non-empty.")
      if (!grepl("^[A-Za-z0-9_-]+$", name)) {
        stop("save_profile(): name must be alphanumeric with underscores/hyphens only.")
      }

      if (is.null(path)) {
        path <- file.path(Sys.getenv("HOME"), ".fmriprepper", "profiles")
      }
      if (!dir.exists(path)) dir.create(path, recursive = TRUE)

      profile_path <- file.path(path, paste0(name, ".rds"))
      if (file.exists(profile_path) && !overwrite) {
        stop("Profile already exists: ", profile_path, "\nUse overwrite=TRUE to replace.")
      }

      # Save configuration (excluding paths which are project-specific)
      profile <- list(
        engine = self$engine,
        args = self$args,
        binds = self$binds,
        env = self$env,
        created = Sys.time(),
        version = packageVersion("fmriprepper")
      )

      saveRDS(profile, profile_path)
      message("Profile saved: ", profile_path)
      invisible(profile_path)
    },

    #' @description
    #' Load a saved configuration profile
    #' @param name Profile name
    #' @param path Directory containing profiles (default: ~/.fmriprepper/profiles/)
    #' @param merge If TRUE, merge with current config; if FALSE, replace
    #' @return self (invisibly)
    load_profile = function(name, path = NULL, merge = TRUE) {
      if (!nzchar(name)) stop("load_profile(): name must be non-empty.")

      if (is.null(path)) {
        path <- file.path(Sys.getenv("HOME"), ".fmriprepper", "profiles")
      }

      profile_path <- file.path(path, paste0(name, ".rds"))
      if (!file.exists(profile_path)) {
        stop("Profile not found: ", profile_path)
      }

      profile <- tryCatch(
        readRDS(profile_path),
        error = function(e) stop("Failed to load profile (file may be corrupted): ", e$message, call. = FALSE)
      )
      if (!is.list(profile)) {
        stop("Invalid profile format: expected a list, got ", paste(class(profile), collapse = "/"), call. = FALSE)
      }
      allowed <- c("engine", "args", "binds", "env", "created", "version")
      unknown <- setdiff(names(profile), allowed)
      if (length(unknown) > 0) {
        stop("Profile contains unexpected fields (possible tampering): ",
             paste(unknown, collapse = ", "), call. = FALSE)
      }

      if (isTRUE(merge)) {
        # Merge: profile values override current, but keep anything not in profile
        self$engine <- utils::modifyList(self$engine, profile$engine %||% list())
        self$args <- utils::modifyList(self$args, profile$args %||% list())
        self$binds <- unique(c(self$binds, profile$binds %||% character()))
        self$env <- utils::modifyList(self$env, profile$env %||% list())
      } else {
        # Replace: use profile values, keeping only essential structure
        self$engine <- profile$engine %||% self$engine
        self$args <- profile$args %||% list()
        self$binds <- profile$binds %||% character()
        self$env <- profile$env %||% list()
      }

      message("Profile loaded: ", name)
      invisible(self)
    },

    #' @description
    #' List available profiles
    #' @param path Directory containing profiles (default: ~/.fmriprepper/profiles/)
    #' @return Character vector of profile names
    list_profiles = function(path = NULL) {
      if (is.null(path)) {
        path <- file.path(Sys.getenv("HOME"), ".fmriprepper", "profiles")
      }
      if (!dir.exists(path)) return(character(0))

      files <- list.files(path, pattern = "\\.rds$", full.names = FALSE)
      sub("\\.rds$", "", files)
    }
  ),

  private = list(
    sh = function(x) shQuote(x, type = "sh"),

    normalize_path = function(path, what = "path") {
      if (length(path) != 1 || is.na(path)) stop(what, " must be a single, non-NA string.")
      path <- as.character(path)
      if (!nzchar(path)) stop(what, " must be non-empty.")
      if (grepl("[\r\n]", path)) stop(what, " must not contain newlines.")
      if (grepl("(^|/|\\\\)\\.\\.(/|\\\\|$)", path)) {
        stop(what, " must not contain '..' path traversal components.")
      }
      path <- path.expand(path)
      normalizePath(path, mustWork = FALSE)
    },

    assert_no_newlines = function(x, what = "value") {
      if (length(x) != 1 || is.na(x)) stop(what, " must be a single, non-NA string.")
      x <- as.character(x)
      if (grepl("[\r\n]", x)) stop(what, " must not contain newlines.")
      invisible(TRUE)
    },

    validate_env_name = function(name) {
      if (length(name) != 1 || is.na(name)) stop("env_set/env_unset: name must be a single, non-NA string.")
      name <- as.character(name)
      if (!nzchar(name)) stop("env_set/env_unset: name must be non-empty.")
      if (!grepl("^[A-Za-z_][A-Za-z0-9_]*$", name)) {
        stop("Invalid environment variable name: ", name)
      }
      name
    },

    validate_subject_label = function(sub, context = "subject") {
      if (length(sub) != 1 || is.na(sub)) stop(context, ": subject label must be a single, non-NA string.")
      sub <- as.character(sub)
      sub <- sub("^sub-", "", sub)
      if (!nzchar(sub)) stop(context, ": subject label must be non-empty.")
      if (!grepl("^[A-Za-z0-9]+$", sub)) {
        stop(context, ": invalid subject label: ", sub, " (expected only letters/digits, without 'sub-').")
      }
      sub
    },

    validate_session_label = function(ses, context = "session") {
      if (length(ses) != 1 || is.na(ses)) stop(context, ": session label must be a single, non-NA string.")
      ses <- as.character(ses)
      ses <- sub("^ses-", "", ses)
      if (!nzchar(ses)) stop(context, ": session label must be non-empty.")
      if (!grepl("^[A-Za-z0-9]+$", ses)) {
        stop(context, ": invalid session label: ", ses, " (expected only letters/digits, without 'ses-').")
      }
      ses
    },

    validate_task_id = function(task, context = "task") {
      if (length(task) != 1 || is.na(task)) stop(context, ": task id must be a single, non-NA string.")
      task <- as.character(task)
      task <- sub("^task-", "", task)
      if (!nzchar(task)) stop(context, ": task id must be non-empty.")
      if (!grepl("^[A-Za-z0-9]+$", task)) {
        stop(context, ": invalid task id: ", task, " (expected only letters/digits, without 'task-').")
      }
      task
    },

    validate_run_label = function(run, context = "run") {
      if (length(run) < 1L) stop(context, ": run label(s) must be non-empty.")

      if (is.numeric(run) || is.integer(run)) {
        run <- as.integer(run)
        if (any(is.na(run)) || any(run < 1L)) {
          stop(context, ": run numbers must be positive integers.")
        }
        # Include both padded and unpadded variants to match common BIDS conventions.
        run2 <- unique(c(as.character(run), sprintf("%02d", run)))
        return(sort(run2))
      }

      run <- as.character(run)
      run <- sub("^run-", "", run)
      bad <- !nzchar(run) | !grepl("^[A-Za-z0-9]+$", run)
      if (any(bad)) stop(context, ": invalid run label: ", paste(unique(run[bad]), collapse = ", "))
      sort(unique(run))
    },

    bids_filter_dir = function() {
      base <- Sys.getenv("FMRIPREPPER_FILTER_DIR", "")
      if (!nzchar(base)) base <- file.path(Sys.getenv("HOME"), ".fmriprepper", "filters")
      if (!dir.exists(base)) dir.create(base, recursive = TRUE)
      base
    },

    json_escape = function(x) {
      x <- gsub("\\\\", "\\\\\\\\", x)
      x <- gsub("\"", "\\\\\"", x)
      x <- gsub("\n", "\\\\n", x)
      x <- gsub("\r", "\\\\r", x)
      x <- gsub("\t", "\\\\t", x)
      x <- gsub("\b", "\\\\b", x)
      x <- gsub("\f", "\\\\f", x)
      x
    },

    to_json = function(x) {
      if (is.null(x)) return("null")

      if (is.list(x)) {
        # Named list => object
        nms <- names(x)
        if (!is.null(nms) && any(nzchar(nms))) {
          parts <- character(0)
          for (nm in nms) {
            parts <- c(parts, paste0("\"", private$json_escape(nm), "\":", private$to_json(x[[nm]])))
          }
          return(paste0("{", paste(parts, collapse = ","), "}"))
        }

        # Unnamed list => array
        vals <- vapply(x, private$to_json, character(1))
        return(paste0("[", paste(vals, collapse = ","), "]"))
      }

      if (is.logical(x)) {
        vals <- ifelse(is.na(x), "null", ifelse(x, "true", "false"))
        if (length(vals) == 1L) return(vals)
        return(paste0("[", paste(vals, collapse = ","), "]"))
      }
      if (is.numeric(x) || is.integer(x)) {
        vals <- ifelse(is.na(x) | is.nan(x), "null",
                       ifelse(is.infinite(x), "null", as.character(x)))
        if (length(vals) == 1L) return(vals)
        return(paste0("[", paste(vals, collapse = ","), "]"))
      }

      if (is.character(x)) {
        if (length(x) == 1L) return(paste0("\"", private$json_escape(x), "\""))
        vals <- paste0("\"", vapply(x, private$json_escape, character(1)), "\"")
        return(paste0("[", paste(vals, collapse = ","), "]"))
      }

      stop("Unsupported JSON value type: ", paste(class(x), collapse = "/"))
    },

    write_bids_filter_file = function(spec, overwrite = TRUE) {
      path_base <- private$bids_filter_dir()

      label <- paste0(
        "runs_", paste(spec$bold$run %||% "none", collapse = "-"),
        "_ses_", paste(spec$bold$session %||% "none", collapse = "-"),
        "_task_", paste(spec$bold$task %||% "none", collapse = "-")
      )
      label <- gsub("[^A-Za-z0-9_-]+", "_", label)
      label <- substr(label, 1, 160)

      path <- file.path(path_base, paste0("bids-filter-", label, ".json"))
      json <- private$to_json(spec)
      private$atomic_write_lines(json, path = path, overwrite = overwrite, tmp_prefix = "fmriprepper-bids-filter-")
      path
    },

    validate_bind_spec = function(spec, context = "bind") {
      private$assert_no_newlines(spec, what = paste0(context, " spec"))
      spec <- as.character(spec)
      if (!nzchar(spec)) stop(context, ": bind spec must be non-empty.")

      parts <- strsplit(spec, ":", fixed = TRUE)[[1]]
      if (length(parts) < 2L || length(parts) > 3L) {
        stop(context, ": invalid bind spec: ", spec, " (expected 'host:container' or 'host:container:ro|rw').")
      }

      host <- parts[[1]]
      container <- parts[[2]]
      opts <- if (length(parts) == 3L) parts[[3]] else NULL

      if (!nzchar(host)) stop(context, ": bind spec host path must be non-empty: ", spec)
      if (!nzchar(container)) stop(context, ": bind spec container path must be non-empty: ", spec)
      if (!startsWith(container, "/")) {
        stop(context, ": bind spec container path must be absolute (start with '/'): ", spec)
      }

      host <- private$normalize_path(host, what = paste0(context, "(host)"))

      if (!is.null(opts)) {
        if (!nzchar(opts)) stop(context, ": bind spec options must be non-empty when provided: ", spec)
        if (!opts %in% c("ro", "rw")) {
          stop(context, ": invalid bind spec options: ", opts, " (expected 'ro' or 'rw').")
        }
        return(paste0(host, ":", container, ":", opts))
      }

      paste0(host, ":", container)
    },

    assert_secure_file = function(path, what = "path") {
      link <- Sys.readlink(path)
      if (nzchar(link)) stop(what, " must not be a symlink: ", path)

      fi <- file.info(path)
      if (is.na(fi$isdir) || isTRUE(fi$isdir)) stop(what, " must be a regular file: ", path)

      mode <- fi$mode
      if (!is.null(mode) && !is.na(mode)) {
        bad_mask <- as.integer(as.octmode("022"))
        if (bitwAnd(as.integer(mode), bad_mask) != 0L) {
          stop(what, " is group/other-writable (refusing for safety): ", path)
        }
      }

      invisible(TRUE)
    },

    atomic_rename_tmp = function(tmp, path, overwrite = FALSE) {
      if (file.exists(path) && isTRUE(file.info(path)$isdir)) stop("Path is a directory: ", path)

      ok <- file.rename(tmp, path)
      if (isTRUE(ok)) return(invisible(path))

      if (!isTRUE(overwrite) || !file.exists(path)) stop("Failed to write file to: ", path)

      out_dir <- dirname(path)
      backup <- tempfile(pattern = "fmriprepper-backup-", tmpdir = out_dir)
      on.exit({
        if (file.exists(backup)) unlink(backup)
      }, add = TRUE)

      if (!isTRUE(file.rename(path, backup))) stop("Failed to overwrite file (could not create backup): ", path)
      ok <- file.rename(tmp, path)
      if (isTRUE(ok)) return(invisible(path))

      # Best-effort restore
      suppressWarnings(file.rename(backup, path))
      stop("Failed to overwrite file at: ", path)
    },

    atomic_write_lines = function(lines, path, overwrite = FALSE, tmp_prefix = "fmriprepper-") {
      if (file.exists(path) && !isTRUE(overwrite)) stop("File exists: ", path, " (set overwrite=TRUE)")

      out_dir <- dirname(path)
      if (!dir.exists(out_dir)) {
        stop("Output directory does not exist: ", out_dir, "\nCreate it with: dir.create('", out_dir, "', recursive=TRUE)")
      }
      tmp <- tempfile(pattern = tmp_prefix, tmpdir = out_dir)
      on.exit({
        if (file.exists(tmp)) unlink(tmp)
      }, add = TRUE)

      writeLines(lines, con = tmp)

      private$atomic_rename_tmp(tmp, path = path, overwrite = overwrite)
    },

    validate_slurm_job_name = function(x, what = "job_name") {
      private$assert_no_newlines(x, what = what)
      x <- as.character(x)
      if (!nzchar(x)) stop(what, " must be non-empty.")
      if (grepl("\\s", x)) stop(what, " must not contain whitespace.")
      if (!grepl("^[A-Za-z0-9][A-Za-z0-9_.-]*$", x)) {
        stop(what, " contains invalid characters: ", x)
      }
      x
    },

    validate_slurm_partition = function(x, what = "partition") {
      private$assert_no_newlines(x, what = what)
      x <- as.character(x)
      if (!nzchar(x)) stop(what, " must be non-empty when set.")
      if (grepl("\\s", x)) stop(what, " must not contain whitespace.")
      if (!grepl("^[A-Za-z0-9][A-Za-z0-9_.-]*$", x)) {
        stop(what, " contains invalid characters: ", x)
      }
      x
    },

    validate_slurm_log_dir = function(x, what = "log_dir") {
      private$assert_no_newlines(x, what = what)
      x <- as.character(x)
      if (!nzchar(x)) stop(what, " must be non-empty.")
      if (grepl("\\s", x)) stop(what, " must not contain whitespace.")
      x
    },

    validate_slurm_scalar = function(x, what) {
      private$assert_no_newlines(x, what = what)
      x <- as.character(x)
      if (!nzchar(x)) stop(what, " must be non-empty.")
      x
    },

    slurm_manifest_n_jobs = function(manifest_path) {
      # Count non-empty rows after header (robust to trailing blank lines)
      lines <- tryCatch(readLines(manifest_path, warn = FALSE), error = function(e) character(0))
      if (length(lines) < 2L) stop("Manifest has no data rows: ", manifest_path)
      data <- lines[-1]
      data <- data[nzchar(trimws(data))]
      if (length(data) < 1L) stop("Manifest has no data rows: ", manifest_path)
      length(data)
    },

    slurm_script_lines = function(manifest_path,
                                 job_name,
                                 cpus_per_task,
                                 mem,
                                 time,
                                 partition,
                                 log_dir,
                                 skip_completed) {
      part_line <- if (is.null(partition)) "" else paste0("#SBATCH --partition=", partition, "\n")

      script <- c(
        "#!/usr/bin/env bash",
        paste0("#SBATCH --job-name=", job_name),
        paste0("#SBATCH --cpus-per-task=", cpus_per_task),
        paste0("#SBATCH --mem=", mem),
        paste0("#SBATCH --time=", time),
        part_line,
        paste0("#SBATCH --output=", log_dir, "/", job_name, "_%A_%a.out"),
        paste0("#SBATCH --error=", log_dir, "/", job_name, "_%A_%a.err"),
        "#SBATCH --array=1-1",
        "",
        "set -euo pipefail",
        "",
        paste0("MANIFEST=", shQuote(normalizePath(manifest_path, mustWork = FALSE), type = "sh")),
        paste0("LOGDIR=", shQuote(log_dir, type = "sh")),
        "mkdir -p \"$LOGDIR\"",
        "",
        "header=$(head -n 1 \"$MANIFEST\" | tr -d $'\\r')",
        "IFS=$'\\t' read -r -a cols <<< \"$header\"",
        "cmd_col=0",
        "completed_col=0",
        "for i in \"${!cols[@]}\"; do",
        "  if [ \"${cols[$i]}\" = \"command\" ]; then cmd_col=$((i+1)); fi",
        "  if [ \"${cols[$i]}\" = \"completed\" ]; then completed_col=$((i+1)); fi",
        "done",
        "if [ \"$cmd_col\" -eq 0 ]; then",
        "  echo \"ERROR: manifest missing a 'command' column\" >&2",
        "  echo \"       header columns: ${cols[*]}\" >&2",
        "  exit 2",
        "fi",
        "",
        "line=$((SLURM_ARRAY_TASK_ID + 1))",
        "row=$(awk -v n=\"$line\" 'NR==n {print}' \"$MANIFEST\" | tr -d $'\\r')",
        "if [ -z \"$row\" ]; then",
        "  echo \"ERROR: no row for SLURM_ARRAY_TASK_ID=$SLURM_ARRAY_TASK_ID (line $line)\" >&2",
        "  exit 3",
        "fi",
        "",
        "cmd=$(echo \"$row\" | awk -F'\\t' -v c=\"$cmd_col\" '{print $c}')",
        "if [ -z \"$cmd\" ]; then",
        "  echo \"ERROR: empty command for SLURM_ARRAY_TASK_ID=$SLURM_ARRAY_TASK_ID\" >&2",
        "  exit 4",
        "fi",
        "case \"$cmd\" in",
        "  *$'\\n'*|*$'\\r'*)",
        "    echo \"ERROR: command contains newline characters\" >&2",
        "    exit 5",
        "    ;;",
        "esac"
      )

      if (isTRUE(skip_completed)) {
        script <- c(script,
                    "",
                    "if [ \"$completed_col\" -ne 0 ]; then",
                    "  done_flag=$(echo \"$row\" | awk -F'\\t' -v c=\"$completed_col\" '{print $c}')",
                    "  if [ \"$done_flag\" = \"TRUE\" ] || [ \"$done_flag\" = \"true\" ]; then",
                    "    echo \"Completed=TRUE in manifest; skipping.\"",
                    "    exit 0",
                    "  fi",
                    "fi"
        )
      }

      c(script,
        "",
        "echo \"RUNNING: $cmd\"",
        "bash -lc \"$cmd\"",
        ""
      )
    },

    slurm_script_lines_packed = function(manifest_path,
                                        job_name,
                                        cpus_per_task,
                                        mem,
                                        time,
                                        partition,
                                        log_dir,
                                        skip_completed,
                                        subjects_per_job,
                                        parallel_subjects,
                                        cpus_per_subject,
                                        launcher) {
      part_line <- if (is.null(partition)) "" else paste0("#SBATCH --partition=", partition, "\n")
      skip_flag <- if (isTRUE(skip_completed)) "true" else "false"

      script <- c(
        "#!/usr/bin/env bash",
        paste0("#SBATCH --job-name=", job_name),
        paste0("#SBATCH --cpus-per-task=", cpus_per_task),
        paste0("#SBATCH --mem=", mem),
        paste0("#SBATCH --time=", time),
        part_line,
        paste0("#SBATCH --output=", log_dir, "/", job_name, "_%A_%a.out"),
        paste0("#SBATCH --error=", log_dir, "/", job_name, "_%A_%a.err"),
        "#SBATCH --array=1-1",
        "",
        "set -euo pipefail",
        "",
        paste0("MANIFEST=", shQuote(normalizePath(manifest_path, mustWork = FALSE), type = "sh")),
        paste0("LOGDIR=", shQuote(log_dir, type = "sh")),
        paste0("CHUNK_SIZE=", as.integer(subjects_per_job)),
        paste0("PARALLEL=", as.integer(parallel_subjects)),
        paste0("CPUS_PER_SUBJECT=", as.integer(cpus_per_subject)),
        paste0("LAUNCHER=", shQuote(launcher, type = "sh")),
        "",
        "mkdir -p \"$LOGDIR\"",
        "",
        "header=$(head -n 1 \"$MANIFEST\" | tr -d $'\\r')",
        "IFS=$'\\t' read -r -a cols <<< \"$header\"",
        "cmd_col=0",
        "completed_col=0",
        "subject_col=0",
        "for i in \"${!cols[@]}\"; do",
        "  if [ \"${cols[$i]}\" = \"command\" ]; then cmd_col=$((i+1)); fi",
        "  if [ \"${cols[$i]}\" = \"completed\" ]; then completed_col=$((i+1)); fi",
        "  if [ \"${cols[$i]}\" = \"subject\" ]; then subject_col=$((i+1)); fi",
        "done",
        "if [ \"$cmd_col\" -eq 0 ]; then",
        "  echo \"ERROR: manifest missing a 'command' column\" >&2",
        "  echo \"       header columns: ${cols[*]}\" >&2",
        "  exit 2",
        "fi",
        "",
        "# Data rows are 0-indexed below (header is line 1).",
        "start=$(( (SLURM_ARRAY_TASK_ID - 1) * CHUNK_SIZE ))",
        "end=$(( start + CHUNK_SIZE - 1 ))",
        "",
        "cmds=()",
        "subs=()",
        "idx=0",
        "while IFS= read -r row; do",
        "  row=${row//$'\\r'/}",
        "  if [ -z \"$row\" ]; then continue; fi",
        "",
        "  if [ \"$idx\" -lt \"$start\" ]; then",
        "    idx=$((idx+1))",
        "    continue",
        "  fi",
        "  if [ \"$idx\" -gt \"$end\" ]; then",
        "    break",
        "  fi",
        "",
        "  IFS=$'\\t' read -r -a fields <<< \"$row\"",
        "  cmd=${fields[$((cmd_col-1))]-}",
        "  if [ -z \"$cmd\" ]; then",
        "    echo \"ERROR: empty command at data row index $idx\" >&2",
        "    exit 4",
        "  fi",
        "  case \"$cmd\" in",
        "    *$'\\n'*|*$'\\r'*)",
        "      echo \"ERROR: command contains newline characters\" >&2",
        "      exit 5",
        "      ;;",
        "  esac",
        "",
        "  sub=\"\"",
        "  if [ \"$subject_col\" -ne 0 ]; then",
        "    sub=${fields[$((subject_col-1))]-}",
        "  fi",
        "",
        paste0("  if ", skip_flag, "; then"),
        "    if [ \"$completed_col\" -ne 0 ]; then",
        "      done_flag=${fields[$((completed_col-1))]-}",
        "      if [ \"$done_flag\" = \"TRUE\" ] || [ \"$done_flag\" = \"true\" ]; then",
        "        idx=$((idx+1))",
        "        continue",
        "      fi",
        "    fi",
        "  fi",
        "",
        "  cmds+=(\"$cmd\")",
        "  subs+=(\"$sub\")",
        "  idx=$((idx+1))",
        "done < <(tail -n +2 \"$MANIFEST\")",
        "",
        "total_rows=$idx",
        "if [ \"$start\" -ge \"$total_rows\" ]; then",
        "  echo \"ERROR: no rows for SLURM_ARRAY_TASK_ID=$SLURM_ARRAY_TASK_ID (start index $start, total rows $total_rows)\" >&2",
        "  exit 3",
        "fi",
        "",
        "if [ \"${#cmds[@]}\" -eq 0 ]; then",
        "  echo \"No commands to run in this chunk (all completed or empty).\"",
        "  exit 0",
        "fi",
        "",
        "echo \"Packed run: ${#cmds[@]} subject(s) (chunk size=$CHUNK_SIZE, parallel=$PARALLEL, launcher=$LAUNCHER)\"",
        "",
        "case \"$LAUNCHER\" in",
        "  srun)",
        "    if ! command -v srun >/dev/null 2>&1; then",
        "      echo \"ERROR: srun not found on PATH (launcher=srun)\" >&2",
        "      exit 6",
        "    fi",
        "    ;;",
        "  parallel)",
        "    if ! command -v parallel >/dev/null 2>&1; then",
        "      echo \"ERROR: GNU parallel not found on PATH (launcher=parallel)\" >&2",
        "      exit 7",
        "    fi",
        "    ;;",
        "  background)",
        "    ;;",
        "  *)",
        "    echo \"ERROR: unknown launcher: $LAUNCHER\" >&2",
        "    exit 8",
        "    ;;",
        "esac",
        "",
        "fail=0",
        "",
        "if [ \"$LAUNCHER\" = \"parallel\" ]; then",
        "  printf '%s\\0' \"${cmds[@]}\" | parallel -0 -j \"$PARALLEL\" --halt now,fail=1 bash -lc {}",
        "  exit $?",
        "fi",
        "",
        "i=0",
        "while [ \"$i\" -lt \"${#cmds[@]}\" ]; do",
        "  batch_end=$(( i + PARALLEL - 1 ))",
        "  if [ \"$batch_end\" -ge \"${#cmds[@]}\" ]; then batch_end=$(( ${#cmds[@]} - 1 )); fi",
        "  pids=()",
        "  for ((j=i; j<=batch_end; j++)); do",
        "    cmd=\"${cmds[$j]}\"",
        "    sub=\"${subs[$j]}\"",
        "    if [ -z \"$sub\" ]; then sub=\"row$((start + j))\"; fi",
        "    echo \"RUNNING: $sub\"",
        "    if [ \"$LAUNCHER\" = \"srun\" ]; then",
        "      srun --exclusive -n 1 -c \"$CPUS_PER_SUBJECT\" bash -lc \"$cmd\" &",
        "    else",
        "      bash -lc \"$cmd\" &",
        "    fi",
        "    pids+=(\"$!\")",
        "  done",
        "",
        "  for pid in \"${pids[@]}\"; do",
        "    wait \"$pid\" || fail=1",
        "  done",
        "",
        "  i=$(( batch_end + 1 ))",
        "done",
        "",
        "exit \"$fail\"",
        ""
      )

      script
    },

    is_template = function(path) {
      isTRUE(grepl("\\{subject\\}|\\{sub\\}", path))
    },

    resolve_work_dir = function(sub) {
      w <- self$paths$work
      if (is.null(w)) return(NULL)
      sub <- private$validate_subject_label(sub, context = "resolve_work_dir()")
      w <- gsub("\\{subject\\}", sub, w)
      w <- gsub("\\{sub\\}", sub, w)
      normalizePath(w, mustWork = FALSE)
    },

    call_method = function(name, ...) {
      as.call(c(list(call("$", as.name("p"), as.name(name))), list(...)))
    },

    render_fmriprep_args = function(sub, work_dir) {
      a <- self$args
      a[["participant-label"]] <- sub

      pos <- c(self$paths$bids, self$paths$out, "participant")
      named <- c("-w", work_dir)

      flags <- unlist(lapply(names(a), function(k) {
        v <- a[[k]]
        if (isFALSE(v) || is.null(v)) return(character(0))
        if (isTRUE(v)) return(paste0("--", k))
        c(paste0("--", k), as.character(v))
      }), use.names = FALSE)

      c(pos, named, flags)
    },

    render_native = function(f_args) {
      binary <- self$engine$binary %||% "fmriprep"
      paste(c(binary, vapply(f_args, private$sh, character(1))), collapse = " ")
    },

    render_docker = function(f_args, work_dir) {
      wrapper <- self$engine$docker_wrapper %||% "fmriprep-docker"
      f_args2 <- f_args

      w_idx <- match("-w", f_args2)
      if (!is.na(w_idx) && length(f_args2) >= w_idx + 1) {
        f_args2 <- f_args2[-c(w_idx, w_idx + 1)]
      }

      cmd <- c(wrapper, "-i", self$engine$image, "-w", work_dir, f_args2)
      paste(vapply(cmd, private$sh, character(1)), collapse = " ")
    },

    render_singularity = function(f_args, work_dir) {
      runtime <- self$engine$runtime %||% "apptainer"

      binds <- c(
        paste0(self$paths$bids, ":/data:ro"),
        paste0(self$paths$out, ":/out"),
        paste0(work_dir, ":/work"),
        self$binds
      )
      bind_args <- as.vector(rbind(rep("-B", length(binds)), binds))

      f_args2 <- f_args
      f_args2[1] <- "/data"
      f_args2[2] <- "/out"
      w_idx <- match("-w", f_args2)
      if (!is.na(w_idx)) f_args2[w_idx + 1] <- "/work"

      env_prefix <- character(0)
      if (length(self$env)) {
        env_prefix <- paste0(names(self$env), "=", vapply(self$env, private$sh, character(1)))
      }

      cmd <- c(runtime, "run", "--cleanenv", bind_args, self$engine$image, f_args2)
      paste(c(env_prefix, vapply(cmd, private$sh, character(1))), collapse = " ")
    }
  )
)
