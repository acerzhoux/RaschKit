#' Create and Run a ConQuest Control File
#'
#' Creates the required project folders, generates a ConQuest label file
#' (`*_lab.txt`), builds a ConQuest control file (`*.cqc`), and optionally
#' runs the model using ConQuest.
#'
#' The function supports:
#' \itemize{
#'   \item Standard Rasch calibration
#'   \item Anchor calibrations
#'   \item Regression models
#'   \item DIF analysis for dichotomous variables
#'   \item DIF analysis for polytomous variables using either subgroup
#'         calibration (`poly_group`) or facet modelling (`poly_facet`)
#'   \item Polytomous item scoring and step DIF models
#' }
#'
#' @param test Character string giving the test name.
#' @param keyDf Data frame containing at least `Item`, `Key`, and
#'   `Max_score`.
#' @param run Character string identifying the run (e.g.,
#'   `"pre_review"` or `"post_review"`).
#' @param codes Vector of valid response codes.
#' @param pid_cols Character string specifying the column(s) containing
#'   person IDs (e.g., `"1"` or `"1-2"`). Default is `NULL`.
#' @param resps_cols Character string specifying the response columns
#'   (e.g., `"20-50"`).
#' @param quick Logical. If `TRUE`, uses quick estimation. Default is
#'   `FALSE`.
#' @param poly_key Logical. Indicates whether polytomous scoring is used.
#'   Default is `FALSE`.
#' @param anchor Logical. If `TRUE`, imports anchor parameters and fixes
#'   item locations accordingly. Default is `FALSE`.
#' @param section_extr Optional character vector containing additional
#'   ConQuest syntax to append to the control file.
#' @param step Logical. If `TRUE`, fits a step model. Default is `FALSE`.
#' @param regr_ls Named list of regressors. Names are variable names and
#'   values are column numbers in the data file.
#' @param DIFVar Name of the DIF grouping variable. Must be lowercase for
#'   ConQuest. Default is `NULL`.
#' @param DIFVar_cols Column number(s) corresponding to `DIFVar`.
#'   Default is `NULL`.
#' @param poly_catgrs Vector of subgroup values for category-by-category
#'   DIF analyses. Default is `NULL`.
#' @param poly_facet Logical. If `TRUE`, fits a facet DIF model using
#'   item-by-group interactions. Default is `FALSE`.
#' @param poly_group Logical. If `TRUE`, calibrates each DIF subgroup
#'   separately. Default is `FALSE`.
#' @param pweight Optional case-weight variable name.
#' @param pw_cols Column number(s) corresponding to `pweight`.
#' @param strRec Optional ConQuest recoding syntax for polytomous items.
#' @param group Optional grouping variable used for reporting or plotting.
#' @param grp_cols Column number(s) corresponding to `group`.
#'
#' @return Invisibly returns the path to the generated `.cqc` file.
#'
#' @examples
#' \dontrun{
#' lab_cqc(
#'   test = "MCQ",
#'   keyDf = keyDf,
#'   run = "pre_review",
#'   codes = 1:4,
#'   pid_cols='1-5',
#'   resps_cols = "20-50"
#' )
#' }
#'
#' @export

lab_cqc1 <- function(
    test, keyDf, run,
    codes, pid_cols = NULL, resps_cols,
    quick = FALSE,
    poly_key = FALSE,
    anchor = FALSE,
    section_extr = NULL,
    step = FALSE,
    regr_ls = NULL,
    DIFVar = NULL,
    DIFVar_cols = NULL,
    poly_catgrs = NULL,
    poly_facet = FALSE,
    poly_group = FALSE,
    pweight = NULL,
    pw_cols = NULL,
    strRec = NULL,
    group = NULL,
    grp_cols = NULL
){

  # ==========================================================
  # create_folders()
  # ==========================================================

  create_folders <- function(DIFVar = NULL){

    folders <- c(
      "data",
      "dataRaw",
      "input",
      "calibration",
      "results",
      "equating",
      "DIF",
      "report",
      if (!is.null(DIFVar)) paste0("DIF/", DIFVar)
    )

    for(i in folders){
      if(!dir.exists(i)) dir.create(i)
    }

    tryCatch(
      {
        fs::dir_copy(
          system.file("rCode", package = "RaschKit"),
          getwd()
        )
      },
      error = function(e) invisible()
    )
  }

  # ==========================================================
  # create_lab()
  # ==========================================================

  create_lab <- function(test, run, keyDf) {# differ from original: use keydf; not read from _Labels.txt

    dir.create(
      file.path("input", run),
      recursive = TRUE,
      showWarnings = FALSE
    )

    write_delim(
      keyDf |> select(Item) |>
        rowid_to_column() |>
        `colnames<-`(
          c("===>", "item")
        ),
      paste0(
        "input/",
        run,
        "/",
        test,
        "_lab.txt"
      ),
      delim = " ",
      col_names = TRUE
    )
  }


  # ==========================================================
  # section_intro()
  # ==========================================================

  section_intro <- function(
    test,
    path_output,
    DIFVar,
    poly_catgrs
  ){

    c(
      if(!is.null(poly_catgrs)){

        c(
          paste(
            "dofor",
            DIFVar,
            "=",
            paste0(poly_catgrs, collapse = ","),
            ";\n"
          ),

          paste("let test =", test, ";\n"),

          paste("let DIFVar =", DIFVar, ";\n")
        )

      },

      if(is.null(poly_catgrs)){
        paste0(
          "let name = ",
          test,
          ";\n"
        )
      },

      paste0(
        "let path = ",
        path_output,
        ";\n"
      ),

      if(is.null(poly_catgrs)){
        "execute;\n"
      },

      if(!is.null(poly_catgrs)){
        paste(
          "title",
          "%DIFVar% - %test% DIF",
          ";\n"
        )
      } else {
        paste(
          "title",
          "MCQ Item Calibration",
          test,
          ";"
        )
      }
    )

  }

  # ==========================================================
  # section_data()
  # ==========================================================

  section_data <- function(
    path_df,
    resps_cols,
    pid_cols,
    regr_ls,
    path_lab,
    DIFVar,
    DIFVar_cols,
    poly_group,
    pweight,
    pw_cols,
    group = NULL,
    grp_cols
  ){

    c(
      paste0(
        "data ",
        path_df,
        ";\n"
      ),

      paste(
        "format responses",
        resps_cols,
        if(!is.null(pid_cols))
          paste("pid", pid_cols),
        if(!is.null(pweight))
          paste(pweight, pw_cols),
        if(!is.null(DIFVar))
          paste(DIFVar, DIFVar_cols),
        if(!is.null(regr_ls))
          paste(
            paste(names(regr_ls), regr_ls),
            collapse = " "
          ),
        if(!is.null(group))
          paste(group, grp_cols),
        ";\n"
      ),

      if(poly_group)
        paste0("group ", DIFVar, ";\n"),

      if(!is.null(group))
        paste0("group ", group, ";\n"),

      paste0(
        "labels << ",
        path_lab,
        ";\n"
      ),

      if(!is.null(pweight))
        paste0(
          "caseweight ",
          pweight,
          ";\n"
        )
    )
  }

  # ==========================================================
  # section_keys()
  # ==========================================================

  section_keys <- function(keyDf) {

    keyDf <- keyDf |>
      mutate(Max_score = as.numeric(Max_score))

    # Multiple key columns?
    if ("Key2" %in% names(keyDf) && any(!is.na(keyDf$Key2))) {

      multiKeyLgt <- TRUE

      ks <- names(select(keyDf, contains("Key")))[-1]

      for (k in ks) {
        keyDf[[k]][is.na(keyDf[[k]])] <- "x"
      }

      lineMulti <- map_chr(
        ks,
        ~ paste0(keyDf[[.x]], collapse = "")
      )

    } else {
      multiKeyLgt <- FALSE
    }

    poly_key <- max(keyDf$Max_score) > 1

    # ===== Step 1: Build key strings =====

    if (poly_key) {

      key_conv <- function(keyDf) {

        max_scr <- max(keyDf$Max_score)
        key_ls <- vector("list", nrow(keyDf))

        for (i in seq_len(nrow(keyDf))) {

          if (keyDf$Key[i] %in% c("x", "X")) {

            key_ls[[i]] <- rep("x", max_scr)

          } else if (keyDf$Max_score[i] == 1) {

            key_ls[[i]] <- c(
              keyDf$Key[i],
              rep("x", max_scr - 1)
            )

          } else {

            i_max <- keyDf$Max_score[i]

            key_ls[[i]] <- c(
              1:i_max,
              rep("x", max_scr - i_max)
            )
          }
        }

        key_ls |>
          unlist() |>
          matrix(
            nrow = nrow(keyDf),
            ncol = max_scr,
            byrow = TRUE
          ) |>
          as.data.frame() |>
          map_chr(~ paste0(.x, collapse = ""))
      }

      keyStrs <- key_conv(keyDf)

    } else {

      # Main key row
      keyRow <- paste0(keyDf$Key, collapse = "")

      # Add additional key rows if present
      keyStrs <- if (multiKeyLgt) {
        c(keyRow, lineMulti)
      } else {
        keyRow
      }
    }

    # ===== Step 2: Generate ConQuest key commands =====

    if (poly_key) {

      cq_key <- map_chr(
        seq_along(keyStrs),
        ~ paste0("key ", keyStrs[[.x]], " !", .x, ";\n")
      )

      if (multiKeyLgt) {
        cq_key <- c(
          cq_key,
          map_chr(
            seq_along(lineMulti),
            ~ paste0("key ", lineMulti[[.x]], " !1;\n")
          )
        )
      }

    } else {

      cq_key <- map_chr(
        seq_along(keyStrs),
        ~ paste0("key ", keyStrs[[.x]], " !1;\n")
      )
    }

    paste0(cq_key, collapse = "")
  }

  # ==========================================================
  # section_specs()
  # ==========================================================

  section_specs <- function(
    anchor,
    test,
    DIFVar,
    poly_catgrs,
    quick,
    run
  ) {

    set_str <- paste0(
      "set addextension=no, ",
      "keeplastest=yes, ",
      "iterlimit=1000, ",
      "memorymodel=3, ",
      "uniquepid=yes, "
    )

    constraint_str <- if (anchor) {

      anc_path <- paste0(
        "input/", run, "/", test, "_anc.txt"
      )

      paste0(
        "constraints=none;\n\n",
        "import anchor_parameters << ",
        anc_path,
        ";\n"
      )

    } else if (quick) {

      "lconstraints=cases;\n"

    } else {

      "constraints=items;\n"
    }

    c(
      paste0(set_str, constraint_str),

      if (!is.null(poly_catgrs)) {
        paste0(
          "Keepcases %",
          DIFVar,
          "%! ",
          DIFVar,
          ";\n"
        )
      }
    )
  }

  # ==========================================================
  # section_model()
  # ==========================================================

  section_model <- function(
    regr_ls,
    codes,
    poly_key,
    DIFVar,
    step,
    poly_group
  ) {

    dif_term <- if (!is.null(DIFVar) && !poly_group) {
      paste0("-", DIFVar, "+item*", DIFVar)
    } else {
      ""
    }

    step_term <- if (poly_key) {

      if (step && !is.null(DIFVar)) {

        paste0("+item*step*", DIFVar)

      } else {

        "+item*step"
      }

    } else {
      ""
    }

    model_str <- paste0(
      "model item",
      dif_term,
      step_term,
      ";\n"
    )

    c(
      if (!is.null(regr_ls)) {
        paste0(
          "Regression ",
          paste(names(regr_ls), collapse = " "),
          ";\n"
        )
      },

      paste0(
        "codes ",
        paste(codes, collapse = ","),
        ";\n"
      ),

      model_str
    )
  }

  # ==========================================================
  # section_estimate()
  # ==========================================================

  section_estimate <- function(
    quick,
    poly_key = FALSE
  ) {

    paste0(
      "estimate ! ",
      "convergence=0.0001, ",
      "iter=7500, ",
      "stderr=", if (quick) "quick" else "empirical", ", ",
      "fit=yes, ",
      "deviancechange=0.000000001, ",
      "matrixout=e, ",
      "nodes=", if (poly_key) 50 else 15,
      ";\n"
    )
  }

  # ==========================================================
  # section_export()
  # ==========================================================

  section_export <- function(
    poly_key,
    step,
    DIFVar,
    poly_catgrs,
    poly_facet,
    poly_group
  ) {

    p <- output_prefix(
      poly_key   = poly_key,
      step       = step,
      DIFVar     = DIFVar,
      poly_catgrs = poly_catgrs,
      poly_facet = poly_facet,
      poly_group = poly_group
    )

    out <- function(cmd, suffix) {
      paste0(cmd, "\t\t\t\t\t\t\t>> ", p, suffix, ";")
    }

    c(
      out("export parameters", "_anc.txt"),
      out("export reg_coefficients", "_reg.txt"),
      out("export covariance", "_cov.txt"),

      out("itanal !estimates=wle,format=summary", "_its.txt"),
      out("itanal !estimates=latent,format=summary,filetype=excel", "_its.xls"),
      out("itanal !estimates=wle,format=summary,filetype=xlsx", "_its.xlsx"),

      out("itanal !estimates=latent", "_itn.txt"),

      if (is.null(DIFVar)) {
        out("itanal !estimates=latent,filetype=excel", "_itn.xls")
      },

      out(
        "itanal !estimates=latent,filetype=xlsx,matrixout=i",
        "_itn.xlsx"
      ),

      out(
        "itanal !estimates=latent,format=export",
        "_opt.txt"
      ),

      out(
        "itanal !estimates=latent,format=export,filetype=excel",
        "_opt.xls"
      ),

      out(
        "show !estimates=wle,Expanded=no,itemlabels=yes",
        "_shw.txt"
      ),

      out(
        "show !estimates=wle,Expanded=no,itemlabels=yes,filetype=excel",
        "_shw.xls"
      ),

      out(
        "show !estimates=wle,filetype=xlsx",
        "_wle_shw.xlsx"
      ),

      out(
        "show !estimates=latent,tables=1:2:3:4:5,filetype=xlsx",
        "_latent_shw.xlsx"
      ),

      if (poly_key && !step) {
        c(
          out("show parameters !table=8", "_del.txt"),
          out("show parameters !table=8,filetype=excel", "_del.xls")
        )
      },

      out("show parameters !table=7", "_thr.txt"),
      out("show parameters !table=7,filetype=excel", "_thr.xls"),
      out("show parameters !table=7,filetype=xlsx", "_thr.xlsx"),

      out("show parameters !table=8", "_dlt.txt"),

      out(
        "export parameters!filetype=xlsx",
        "_par.xlsx"
      ),

      out("fit", "_res.txt"),

      out(
        "show cases !estimates=wle,filetype=excel",
        "_cas.xls"
      ),

      out(
        "show cases !estimates=wle,filetype=xlsx",
        "_wle.xlsx"
      ),

      if (is.null(DIFVar)) {
        out("put", "_compressed.CQS")
      },

      "itanal ! matrixout=i;\n",

      out("put ! compress=no", ".CQS\n")
    )
  }

  # ==========================================================
  # output_prefix()
  # ==========================================================

  output_prefix <- function(
    poly_key,
    step,
    DIFVar,
    poly_catgrs,
    poly_facet,
    poly_group
  ) {

    p <- if (!is.null(poly_catgrs)) {

      paste0("%path%\\%test%_%", DIFVar, "%")

    } else if (poly_facet) {

      "%path%\\%name%_facet"

    } else if (poly_group) {

      "%path%\\%name%_group"

    } else {

      "%path%\\%name%"
    }

    if (poly_key && step) {
      p <- paste0(p, "_step")
    }

    p
  }

  # ==========================================================
  # Main
  # ==========================================================

  create_folders(DIFVar = DIFVar)
  create_lab(test = test, run = run, keyDf)

  p <- output_prefix(
    poly_key    = poly_key,
    step        = step,
    DIFVar      = DIFVar,
    poly_catgrs = poly_catgrs,
    poly_facet  = poly_facet,
    poly_group  = poly_group
  )

  path_output <- if (is.null(DIFVar)) {
    paste0("calibration/", run)
  } else {
    paste0("DIF/", DIFVar)
  }

  path_lab <- paste0(
    "input/", run, "/", test, "_lab.txt"
  )

  path_df <- if (is.null(DIFVar)) {
    paste0(
      "data/", run, "/", test, "_Data.txt"
    )
  } else {
    paste0(
      "data/", test, "_", DIFVar, ".txt"
    )
  }

  cqc <- c(
    section_intro(
      test,
      path_output,
      DIFVar,
      poly_catgrs
    ),

    paste0(
      "export logfile >> ",
      p,
      "_log.txt;"
    ),

    section_data(
      path_df,
      resps_cols,
      pid_cols,
      regr_ls,
      path_lab,
      DIFVar,
      DIFVar_cols,
      poly_group,
      pweight,
      pw_cols,
      group,
      grp_cols
    ),

    section_keys(keyDf),
    section_specs(anchor, test, DIFVar, poly_catgrs, quick, run),

    if (!is.null(section_extr)) section_extr,

    if (poly_key) strRec,

    section_model(
      regr_ls,
      codes,
      poly_key,
      DIFVar,
      step,
      poly_group
    ),

    section_estimate(
      quick,
      poly_key
    ),

    section_export(
      poly_key,
      step,
      DIFVar,
      poly_catgrs,
      poly_facet,
      poly_group
    ),

    "reset;",
    if (!is.null(poly_catgrs)) "enddo;",
    "quit;"
  ) |>
    str_replace_all("\\s+;", ";")

  cqc_file <- if (is.null(DIFVar)) {
    paste0(test, ".cqc")
  } else if (poly_facet) {
    paste0(DIFVar, "_", test, "_facet.cqc")
  } else if (poly_group) {
    paste0(DIFVar, "_", test, "_group.cqc")
  } else if (poly_key && step) {
    paste0(DIFVar, "_", test, "_step.cqc")
  } else {
    paste0(DIFVar, "_", test, ".cqc")
  }

  dir.create(
    file.path("input", run),
    recursive = TRUE,
    showWarnings = FALSE
  )

  cqc_path <- file.path(
    "input",
    run,
    cqc_file
  )

  writeLines(cqc, cqc_path)

  conquestr::ConQuestCall(
    cqc = cqc_path,
    cqExe = file.path(
      "C:",
      "Program Files",
      "ACER ConQuest",
      "ConQuestConsole.exe"
    ),
    stdout = NULL
  )

  invisible(cqc_path)

}
