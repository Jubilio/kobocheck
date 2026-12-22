#!/usr/bin/env Rscript
# kobo_validator.R - deterministic half of the kobo-validator subagent.
#
#   check    run kobocheck + repeat-group checks, write masked files for the agent
#   context  show the answers needed to judge one flag (PII masked)
#   verify   test the agent's proposals against the form and the data,
#            then write the workbook a person approves
#   apply    apply only the rows a person approved and re-run the checks
#
# The raw file is never modified. Needs: kobocheck (>= 0.2.0), readxl, openxlsx.

if (!l10n_info()[["UTF-8"]]) for (z in c("C.UTF-8", "en_US.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", z)))) break
for (z in c("kobocheck", "readxl", "openxlsx")) if (!requireNamespace(z, quietly = TRUE)) {
  message("ERROR: R package '", z, "' is not installed"); quit(status = 2, save = "no") }
if (utils::packageVersion("kobocheck") < "0.2.0") { message("ERROR: kobocheck 0.2.0 or later is needed"); quit(status = 2, save = "no") }
suppressPackageStartupMessages(library(kobocheck))

DECISIONS <- c("recode_other", "change_response", "blank_response", "remove_survey",
               "no_action", "follow_up")
REMOVABLE <- c("dup_uuid", "dup_answers", "near_duplicate", "duration_short",
               "duration_long", "duration_negative")
RULE_CHECKS <- c("constraint", "choice_not_in_list", "skip_logic_answered",
                 "sm_exclusive", "sm_parent_child")
PII_VALUE <- paste0("[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}|(\\+|00)\\d[\\d\\s()-]{7,}|",
                    "(?<!\\d)8[2-7][\\s-]?\\d{3}[\\s-]?\\d{4}(?!\\d)")

die <- function(...) { message("ERROR: ", ...); quit(status = 2, save = "no") }
nz <- function(x) !is.na(x) & nzchar(trimws(x))
or <- function(a, b) if (is.null(a)) b else a
sep_split <- function(x, s = ",") { v <- trimws(strsplit(x, s, fixed = TRUE)[[1]]); v[nzchar(v)] }
tokens <- function(x) if (nz(x)) strsplit(trimws(x), "\\s+")[[1]] else character()

parse_args <- function(a) {
  o <- list(); i <- 1
  while (i <= length(a)) {
    if (!startsWith(a[i], "--")) die("unexpected argument: ", a[i])
    if (i == length(a)) die("missing value for ", a[i])
    o[[gsub("-", "_", substring(a[i], 3))]] <- a[i + 1]; i <- i + 2
  }
  o
}
need <- function(o, ...) for (k in c(...)) if (is.null(o[[k]])) die("missing --", gsub("_", "-", k))
write_csv <- function(d, p) utils::write.csv(d, p, row.names = FALSE, na = "", fileEncoding = "UTF-8")
read_csv <- function(p) {
  d <- utils::read.csv(p, colClasses = "character", na.strings = "", check.names = FALSE, encoding = "UTF-8")
  names(d) <- sub("^\ufeff", "", names(d)); d
}

# ---- load and check ---------------------------------------------------------

make_cfg <- function(o) {
  l <- list()
  for (k in c("uuid_col", "enumerator_col")) if (!is.null(o[[k]])) l[[k]] <- o[[k]]
  for (k in c("min_duration", "max_duration", "outlier_z")) if (!is.null(o[[k]])) {
    l[[k]] <- suppressWarnings(as.numeric(o[[k]])); if (is.na(l[[k]])) die("--", k, " must be a number")
  }
  if (!is.null(o$dk_codes)) l$dk_codes <- as.numeric(sep_split(o$dk_codes))
  # a declared "don't know" code is expected, so do not flag it as suspicious
  if (!is.null(o$dk_codes)) l$special_codes <- setdiff(kc_config()$special_codes, l$dk_codes)
  if (!is.null(o$pii_terms)) l$pii_terms <- sep_split(o$pii_terms)
  do.call(kc_config, l)
}

flag_key <- function(f) paste(f$uuid, f$question, f$check_id, sep = "\r")

load_run <- function(o) {
  for (k in c("data", "form", "audit")) if (!is.null(o[[k]]) && !file.exists(o[[k]])) die("file not found: ", o[[k]])
  form <- read_xlsform(o$form)
  data <- read_kobo_data(o$data, form)
  cfg <- make_cfg(o)
  audit <- if (!is.null(o$audit)) read_audits(o$audit) else NULL
  res <- run_checks(data, form, cfg, audit)
  log <- build_cleaning_log(res)
  if (nrow(log)) log <- cbind(flag_id = sprintf("F%04d", seq_len(nrow(log))), log, stringsAsFactors = FALSE)
  else log <- cbind(flag_id = character(), log)
  # identical situations share a group, so one decision can cover many rows
  survey_level <- !nz(log$question) | grepl("dup_uuid", log$check_id)
  gk <- ifelse(survey_level, paste(log$uuid, log$check_id),
               paste(log$question, log$check_id, tolower(or(log$old_value, "")), sep = "\r"))
  # short or long surveys: one decision per enumerator
  dur <- log$check_id %in% c("duration_short", "duration_long")
  gk[dur] <- paste(log$enumerator, log$check_id)[dur]
  # these depend on the rest of the record, so never group them
  solo <- grepl("^lc_|outlier|skip_logic|required|constraint|sm_|dup_uuid", log$check_id)
  gk[solo] <- log$flag_id[solo]
  log$group_id <- if (nrow(log)) sprintf("G%04d", match(gk, unique(gk))) else character()
  oq <- other_questions(form)
  log$parent <- oq$parent[match(log$question, oq$question)]
  list(form = form, data = data, cfg = cfg, audit = audit, res = res, log = log)
}

pii_columns <- function(r) unique(c(sub("/.*$", "", r$res$pii$question), r$res$cfg$enumerator_col,
  r$form$questions$name[r$form$questions$base_type %in% c("geopoint", "geotrace", "geoshape",
                                                         "image", "audio", "video", "file")]))
mask <- function(question, value, pii) {
  value <- ifelse(is.na(value), "", value)
  hide <- sub("/.*$", "", ifelse(is.na(question), "", question)) %in% pii & nzchar(value)
  value[hide] <- "[PII]"
  gsub(PII_VALUE, "[PII]", value, perl = TRUE)
}
enum_alias <- function(r) {
  e <- r$cfg$enumerator_col; if (is.null(e)) e <- r$res$cfg$enumerator_col
  if (is.null(e)) return(NULL)
  v <- sort(unique(stats::na.omit(r$data[[e]])))
  stats::setNames(sprintf("E%02d", seq_along(v)), v)
}

check_repeats <- function(o, r) {
  none <- data.frame(sheet = character(), uuid = character(), row_index = character(),
    question = character(), old_value = character(), issue = character(), check_id = character())
  if (!grepl("\\.xlsx?$", o$data, ignore.case = TRUE)) return(list(flags = none, notes = character()))
  s <- r$form$survey; qs <- r$form$questions
  rq <- qs$name[qs$in_repeat]
  sheets <- readxl::excel_sheets(o$data)[-1]
  notes <- character(); out <- list(none)
  if (length(rq) && !length(sheets)) notes <- "The form has repeat groups but the export has no repeat sheets."
  main <- r$data; uc <- r$res$cfg$uuid_col
  add <- function(sheet, uuid, idx, q, old, issue, id) if (length(uuid))
    out[[length(out) + 1]] <<- data.frame(sheet = sheet, uuid = uuid, row_index = idx, question = q,
      old_value = old, issue = issue, check_id = id, stringsAsFactors = FALSE)
  for (sh in sheets) {
    d <- read_kobo_data(o$data, r$form, sheet = sh)
    if (!nrow(d) || !any(names(d) %in% rq)) { notes <- c(notes, paste0("Sheet '", sh, "': no repeat questions found, not checked.")); next }
    m <- if ("_submission__uuid" %in% names(d)) match(d[["_submission__uuid"]], main[[uc]])
         else if (all(c("_parent_index") %in% names(d)) && "_index" %in% names(main)) match(d[["_parent_index"]], main[["_index"]])
         else NULL
    if (is.null(m)) { notes <- c(notes, paste0("Sheet '", sh, "': no link to the main sheet, not checked.")); next }
    idx <- if ("_index" %in% names(d)) d[["_index"]] else as.character(seq_len(nrow(d)))
    orphan <- is.na(m)
    add(sh, ifelse(is.na(d[["_submission__uuid"]] %||0% NA), "", d[["_submission__uuid"]] %||0% "")[orphan],
        idx[orphan], "", "", "Repeat row has no matching survey in the main sheet", "repeat_orphan")
    # expected number of rows, when the form declares repeat_count
    b <- which(grepl("^begin[ _]repeat", s$type) & substr(s$name, 1, 31) == sh)
    if (length(b) == 1 && "repeat_count" %in% names(s) && nz(s$repeat_count[b])) {
      ex <- s$repeat_count[b]
      if (nz(s$relevant[b])) ex <- paste0("if(", s$relevant[b], ", ", ex, ", 0)")
      want <- tryCatch(suppressWarnings(as.numeric(eval_xpath(ex, main))), error = function(e) NULL)
      if (is.null(want)) notes <- c(notes, paste0("Sheet '", sh, "': repeat_count could not be evaluated."))
      else {
        got <- tabulate(m[!orphan], nrow(main)); want[is.na(want)] <- 0
        bad <- which(got != want)
        add(sh, main[[uc]][bad], "", sh, as.character(got[bad]),
            sprintf("%d rows in the repeat, form expects %d", as.integer(got[bad]), as.integer(want[bad])), "repeat_count")
      }
    } else notes <- c(notes, paste0("Sheet '", sh, "': no repeat_count in the form, number of rows not checked."))
    # form rules on the repeat rows, with the parent's answers joined in
    d2 <- d[!orphan, , drop = FALSE]
    if (!nrow(d2)) next
    extra <- setdiff(names(main), names(d2))
    d2[extra] <- main[m[!orphan], extra, drop = FALSE]
    d2$.rid <- paste(main[[uc]][m[!orphan]], idx[!orphan], sep = "#")
    f2 <- r$form
    f2$questions <- f2$questions[f2$questions$in_repeat & f2$questions$name %in% names(d), , drop = FALSE]
    f2$questions$in_repeat <- FALSE
    c2 <- r$cfg; c2$uuid_col <- ".rid"
    c2$checks <- c("skip_logic", "required", "constraints", "choices", "select_multiple", "special_values")
    rr <- run_checks(d2, f2, c2)
    fl <- rr$flags
    add(sh, sub("#[^#]*$", "", fl$uuid), sub("^.*#", "", fl$uuid), fl$question, fl$old_value, fl$issue, fl$check_id)
    if (nrow(rr$not_checked)) notes <- c(notes, paste0("Sheet '", sh, "': not evaluated - ",
      rr$not_checked$question, " (", rr$not_checked$reason, ")"))
  }
  list(flags = do.call(rbind, out), notes = notes)
}
`%||0%` <- function(a, b) if (is.null(a)) b else a

state_path <- function(out) file.path(out, "agent", "run.dcf")
save_state <- function(o) {
  k <- setdiff(names(o), "proposals")
  p <- unlist(o[k]); f <- names(p) %in% c("data", "form", "audit")
  p[f] <- normalizePath(p[f], winslash = "/")
  write.dcf(as.data.frame(as.list(c(p, md5 = unname(tools::md5sum(o$data)), md5_form = unname(tools::md5sum(o$form))))),
            state_path(o$out), width = 100000)
}
load_state <- function(o) {
  need(o, "out")
  if (!file.exists(state_path(o$out))) die("no run in ", o$out, " - use 'check' first")
  s <- as.list(as.data.frame(read.dcf(state_path(o$out)), stringsAsFactors = FALSE))
  for (k in c("data", "form")) if (!file.exists(s[[k]])) die("file not found: ", s[[k]])
  if (!identical(unname(tools::md5sum(s$data)), s$md5) || !identical(unname(tools::md5sum(s$form)), s$md5_form))
    die("the data or the form changed since 'check' - run 'check' again")
  s$out <- o$out; s
}

# ---- check ------------------------------------------------------------------

cmd_check <- function(o) {
  need(o, "data", "form", "out")
  dir.create(file.path(o$out, "agent"), recursive = TRUE, showWarnings = FALSE)
  r <- load_run(o); pii <- pii_columns(r); al <- enum_alias(r)
  save_state(o)
  l <- r$log; ag <- file.path(o$out, "agent")
  fl <- data.frame(flag_id = l$flag_id, group_id = l$group_id, uuid = l$uuid,
    enumerator = if (is.null(al)) rep("", nrow(l)) else unname(al[l$enumerator]), question = l$question,
    label = l$question_label, parent = l$parent, old_value = mask(l$question, l$old_value, pii),
    check_id = l$check_id, issue = mask("", l$issue, character()), stringsAsFactors = FALSE)
  write_csv(fl, file.path(ag, "flags.csv"))
  g <- if (nrow(fl)) do.call(rbind, lapply(split(fl, factor(fl$group_id, unique(fl$group_id))), function(x)
    data.frame(group_id = x$group_id[1], n = nrow(x), first_flag = x$flag_id[1], question = x$question[1],
      parent = x$parent[1], old_value = if (length(unique(x$old_value)) > 1) "(several)" else x$old_value[1],
      enumerator = paste(unique(x$enumerator), collapse = " "), check_id = x$check_id[1], issue = if (length(unique(x$issue)) > 1) paste0(x$issue[1], " (and similar)") else x$issue[1],
      stringsAsFactors = FALSE))) else data.frame(group_id = character())
  write_csv(g, file.path(ag, "groups.csv"))
  q <- r$form$questions
  used <- unique(c(sub("/.*$", "", l$question), stats::na.omit(l$parent)))
  lists <- unique(stats::na.omit(q$list_name[q$name %in% used]))
  ch <- r$form$choices; lc <- grep("^label", names(ch), value = TRUE)
  ch <- ch[ch$list_name %in% lists, c("list_name", "name", lc), drop = FALSE]
  ch <- merge(data.frame(question = q$name, type = q$base_type, list_name = q$list_name)[q$name %in% used & !is.na(q$list_name), ],
              ch, by = "list_name", sort = FALSE)
  write_csv(ch, file.path(ag, "choices.csv"))
  es <- enumerator_summary(r$res)
  if (!is.null(es)) { es$enumerator <- ifelse(es$enumerator %in% names(al), al[es$enumerator], "(missing)")
                      write_csv(es, file.path(ag, "enumerators.csv")) }
  rp <- check_repeats(o, r); rp$flags$old_value <- mask(rp$flags$question, rp$flags$old_value, pii)
  write_csv(rp$flags, file.path(ag, "repeat_flags.csv"))
  nc <- r$res$not_checked
  cat("surveys:", nrow(r$data), " flags:", nrow(l), " decisions needed (groups):", length(unique(l$group_id)),
      " surveys flagged:", length(unique(l$uuid)), "\n")
  cat("uuid column:", r$res$cfg$uuid_col, "| enumerator column:", or(r$res$cfg$enumerator_col, "NOT FOUND"),
      "| audit file:", if (is.null(o$audit)) "no (durations use start/end)" else "yes", "\n")
  cat("duration bounds:", r$cfg$min_duration, "-", r$cfg$max_duration, "min | dk codes:", paste(r$cfg$dk_codes, collapse = ", "), "\n\n")
  if (nrow(l)) print(as.data.frame(table(check_id = l$check_id), responseName = "flags"), row.names = FALSE)
  cat("\nrepeat-group flags:", nrow(rp$flags), "\n"); for (n in rp$notes) cat(" -", n, "\n")
  cat("columns masked in the agent files:", if (length(pii)) paste(pii, collapse = ", ") else "none", "\n")
  cat("expressions NOT evaluated:", nrow(nc), "\n")
  if (nrow(nc)) for (i in seq_len(nrow(nc))) cat(" -", nc$question[i], "[", nc$check[i], "]", nc$reason[i], "\n")
  cat("\nfiles in", ag, "\n")
}

# ---- context ----------------------------------------------------------------

resolve_ref <- function(ref, l) if (grepl("^G", ref)) which(l$group_id == ref) else which(l$flag_id == ref)

cmd_context <- function(o) {
  need(o, "ref"); s <- load_state(o); r <- load_run(s); l <- r$log; pii <- pii_columns(r)
  q <- r$form$questions; lc <- r$form$logical_checks
  vars_in <- function(x) { x <- x[nz(x)]; unique(gsub("[${} ]", "", unlist(regmatches(x, gregexpr("\\$\\{[^}]+\\}", x))))) }
  for (ref in sep_split(o$ref)) {
    ix <- resolve_ref(ref, l)
    if (!length(ix)) { cat(ref, ": not found\n"); next }
    if (length(ix) > 5) { cat(ref, ":", length(ix), "rows, showing 5\n"); ix <- ix[1:5] }
    for (i in ix) {
      base <- sub("/.*$", "", or(l$question[i], "")); k <- match(base, q$name)
      ids <- sep_split(l$check_id[i])
      rule <- if (!is.null(lc)) lc[lc$check_id %in% ids, , drop = FALSE] else NULL
      show <- unique(c(base, stats::na.omit(l$parent[i]), if (!is.na(k)) vars_in(c(q$effective_relevant[k], q$constraint[k])),
                       if (!is.null(rule)) vars_in(rule$expression), if (!is.null(o$questions)) sep_split(o$questions)))
      show <- show[show %in% names(r$data)]
      cat("\n", l$flag_id[i], " ", l$check_id[i], " uuid ", l$uuid[i], "\n  ", mask("", l$issue[i], character()), "\n", sep = "")
      if (!is.na(k)) cat("  relevant: ", if (nz(q$effective_relevant[k])) q$effective_relevant[k] else "-", "\n  constraint: ", if (nz(q$constraint[k])) q$constraint[k] else "-", "\n", sep = "")
      if (!is.null(rule) && nrow(rule)) cat("  rule:", rule$expression, "\n")
      for (w in which(r$data[[r$res$cfg$uuid_col]] == l$uuid[i])) {
        v <- mask(show, vapply(show, function(z) as.character(r$data[[z]][w]), ""), pii)
        cat("   ", paste0(show, " = ", ifelse(nzchar(v), v, "(empty)"), collapse = "; "), "\n")
      }
    }
  }
}

# ---- verify -----------------------------------------------------------------

value_ok <- function(name, v, r) {
  q <- r$form$questions; k <- match(name, q$name)
  if (is.na(k)) return("question is not in the form")
  allowed <- r$form$choices$name[r$form$choices$list_name %in% q$list_name[k]]
  if (q$or_other[k]) allowed <- c(allowed, "other")
  t <- tokens(v)
  if (!length(t)) return("new_value is empty")
  if (q$base_type[k] == "select_one" && length(t) != 1) return("select_one takes exactly one option")
  if (length(allowed) && any(!t %in% allowed)) return(paste0("not in choice list '", q$list_name[k], "': ", paste(setdiff(t, allowed), collapse = ", ")))
  if (length(t) > 1 && any(t %in% r$cfg$exclusive_options)) return("exclusive option combined with others")
  ""
}

# one flag + one proposal -> cell edits (data.frame question/new_value/change_type) or a refusal
expand <- function(p, f, r) {
  no <- function(...) list(bad = paste0(...))
  ed <- function(q, v, ct) data.frame(question = q, new_value = v, change_type = ct, stringsAsFactors = FALSE)
  d <- p$decision; q <- r$form$questions; ids <- sep_split(f$check_id)
  type <- q$base_type[match(f$question, q$name)]
  # columns created by or_other are answers although the form does not list them
  if (is.na(type) && nz(f$question) && "other_response" %in% ids) type <- "text"
  if (!d %in% DECISIONS) return(no("unknown decision '", d, "'"))
  if (!nz(p$rationale)) return(no("rationale is empty"))
  if (!p$confidence %in% c("high", "medium", "low")) return(no("confidence must be high, medium or low"))
  if (d == "follow_up") return(if (nz(p$question_for_team)) list(edits = NULL) else no("follow_up needs question_for_team"))
  if (d == "no_action") return(list(edits = NULL))
  if (p$confidence == "low") return(no("low confidence: use follow_up instead of changing data"))
  if (d == "remove_survey") {
    if (!all(ids %in% REMOVABLE)) return(no("remove_survey is only allowed on duplicate or duration flags"))
    return(list(edits = ed(f$question, NA, "remove_survey")))
  }
  if (!nz(f$question) || is.na(type)) return(no(d, " is not possible on this flag: use no_action, remove_survey or follow_up"))
  if (d == "blank_response") return(list(edits = ed(f$question, NA, "blank_response")))
  if (d == "recode_other") {
    if (!"other_response" %in% ids || !nz(f$parent)) return(no("recode_other needs an 'other' text flag with a parent question"))
    if (p$new_value %in% "other") return(no("recoding to 'other' changes nothing: use no_action"))
    ptype <- q$base_type[match(f$parent, q$name)]
    cur <- r$data[[f$parent]][match(f$uuid, r$data[[r$res$cfg$uuid_col]])]
    v <- tokens(p$new_value)
    if (ptype %in% "select_multiple") v <- unique(c(setdiff(tokens(cur), "other"), v))
    v <- paste(v, collapse = " "); e <- value_ok(f$parent, v, r)
    if (nzchar(e)) return(no(e))
    return(list(edits = rbind(ed(f$parent, v, "change_response"), ed(f$question, NA, "blank_response"))))
  }
  # change_response: only where the right answer can be read from the form's own options
  if (!type %in% c("select_one", "select_multiple"))
    return(no("this ", type, " value cannot be corrected without confirmation: use follow_up or blank_response"))
  e <- value_ok(f$question, p$new_value, r)
  if (nzchar(e)) no(e) else list(edits = ed(f$question, paste(tokens(p$new_value), collapse = " "), "change_response"))
}

as_log <- function(f, e, p) data.frame(uuid = f$uuid, enumerator = f$enumerator, question = e$question,
  question_label = f$question_label, old_value = f$old_value, new_value = e$new_value, change_type = e$change_type,
  issue = f$issue, check_id = f$check_id, check_type = f$check_type,
  check_binding = paste(e$question, f$uuid, sep = " ~/~ "), comment = p$rationale, flag_id = f$flag_id, stringsAsFactors = FALSE)

fix_old <- function(log, r) { # old values always come from the data, never from the agent
  uc <- r$data[[r$res$cfg$uuid_col]]
  for (i in which(!grepl("dup_uuid", log$check_id) & log$question %in% names(r$data)))
    log$old_value[i] <- r$data[[log$question[i]]][match(log$uuid[i], uc)]
  log
}

side_effects <- function(log, r) {
  a <- apply_cleaning_log(r$data, log, r$form, r$res$cfg$uuid_col)
  n <- run_checks(a$data, r$form, r$cfg, r$audit)
  list(applied = a, after = n, new = n$flags[!flag_key(n$flags) %in% flag_key(r$res$flags), , drop = FALSE])
}

cmd_verify <- function(o) {
  need(o, "proposals"); s <- load_state(o); r <- load_run(s); l <- r$log
  cols <- c("ref", "decision", "new_value", "confidence", "rationale", "question_for_team")
  p <- do.call(rbind, lapply(sep_split(o$proposals), function(f) {
    if (!file.exists(f)) die("file not found: ", f)
    d <- read_csv(f); miss <- setdiff(cols, names(d))
    if (length(miss)) die(basename(f), " lacks: ", paste(miss, collapse = ", "))
    d[cols] }))
  p[] <- lapply(p, trimws); p$decision <- tolower(p$decision); p$confidence <- tolower(p$confidence)
  dupref <- unique(p$ref[duplicated(p$ref)]); if (length(dupref)) die("more than one proposal for: ", paste(dupref, collapse = ", "))
  bad_ref <- setdiff(p$ref, c(l$flag_id, l$group_id)); if (length(bad_ref)) die("unknown ref: ", paste(bad_ref, collapse = ", "))
  pi <- match(l$flag_id, p$ref); gi <- match(l$group_id, p$ref); pi[is.na(pi)] <- gi[is.na(pi)]  # flag beats group
  n <- nrow(l)
  st <- rep("ok", n); note <- rep("", n); edits <- vector("list", n)
  for (i in seq_len(n)) {
    if (is.na(pi[i])) { st[i] <- "missing"; note[i] <- "no proposal"; next }
    x <- expand(p[pi[i], ], l[i, ], r)
    if (!is.null(x$bad)) { st[i] <- "rejected"; note[i] <- x$bad; next }
    if (!is.null(x$edits)) edits[[i]] <- as_log(l[i, ], x$edits, p[pi[i], ])
    if (p$decision[pi[i]] == "no_action" && any(sep_split(l$check_id[i]) %in% RULE_CHECKS)) {
      st[i] <- "warning"; note[i] <- "the clean data will still break this form rule" }
  }
  reject <- function(ids, why) { k <- l$flag_id %in% ids & st != "rejected"
    st[k] <<- "rejected"; note[k] <<- why; edits[k] <<- list(NULL) }
  all_edits <- function() do.call(rbind, edits)
  # two proposals writing different things to the same cell
  a <- all_edits()
  if (!is.null(a)) {
    a <- a[a$change_type != "remove_survey", ]
    cell <- paste(a$uuid, a$question); val <- paste(a$change_type, a$new_value)
    clash <- cell[vapply(cell, function(z) length(unique(val[cell == z])) > 1, TRUE)]
    reject(a$flag_id[cell %in% clash], "conflicts with another proposal for the same answer")
  }
  # never delete every copy of a duplicate
  rm_ids <- function() { a <- all_edits(); if (is.null(a)) character() else a$flag_id[a$change_type == "remove_survey"] }
  g <- ifelse(grepl("dup_uuid", l$check_id), l$uuid, ifelse(grepl("dup_answers", l$check_id),
              sub("^.*duplicate group (\\d+).*$", "dg\\1", l$issue), NA))
  for (z in unique(stats::na.omit(g))) { k <- l$flag_id[g %in% z]
    if (all(k %in% rm_ids())) reject(k, "removes every copy of this duplicate: keep one") }
  # dry run: apply everything, re-run all checks, look for problems that did not exist before
  a <- all_edits(); before <- nrow(r$res$flags); after <- before
  if (!is.null(a) && nrow(a)) {
    for (pass in 1:3) {
      fx <- side_effects(fix_old(a, r), r); hard <- fx$new[fx$new$check_id %in% c(RULE_CHECKS, "dup_uuid", "dup_answers") | grepl("^lc_", fx$new$check_id), ]
      ids <- unique(a$flag_id[a$uuid %in% hard$uuid])
      if (!length(ids)) break
      for (u in unique(hard$uuid)) reject(a$flag_id[a$uuid == u], paste0("creates a new problem: ",
        paste(unique(paste(hard$question[hard$uuid == u], hard$check_id[hard$uuid == u])), collapse = "; ")))
      a <- all_edits(); if (is.null(a) || !nrow(a)) break
    }
    if (!is.null(a) && nrow(a)) {
      fx <- side_effects(fix_old(a, r), r); after <- nrow(fx$after$flags)
      for (j in seq_len(nrow(fx$new))) {
        k <- which(l$uuid == fx$new$uuid[j] & l$flag_id %in% a$flag_id & st != "rejected")
        st[k] <- "warning"
        note[k] <- trimws(paste0(note[k], ifelse(nzchar(note[k]), "; ", ""), "side effect: ", fx$new$question[j], " ", fx$new$check_id[j]))
      }
    }
  }
  rv <- data.frame(flag_id = l$flag_id, uuid = l$uuid, enumerator = l$enumerator, question = l$question,
    question_label = l$question_label, old_value = l$old_value, issue = l$issue, check_id = l$check_id,
    proposed = p$decision[pi], proposed_new_value = p$new_value[pi], confidence = p$confidence[pi],
    rationale = p$rationale[pi], question_for_team = p$question_for_team[pi], check_status = st, check_note = note,
    approve = NA_character_, final_change_type = NA_character_, final_new_value = NA_character_,
    comment = NA_character_, stringsAsFactors = FALSE)
  bad <- rv$check_status %in% c("rejected", "missing")
  cat("flags:", n, " ok:", sum(st == "ok"), " warning:", sum(st == "warning"), " rejected:", sum(st == "rejected"),
      " missing:", sum(st == "missing"), "\n")
  if (any(bad)) for (i in which(bad)) cat(" ", rv$flag_id[i], l$group_id[i], st[i], "-", note[i], "\n")
  if (any(st == "warning")) for (i in which(st == "warning")) cat(" ", rv$flag_id[i], "warning -", note[i], "\n")
  if (n) print(as.data.frame(table(decision = rv$proposed, confidence = rv$confidence), responseName = "flags") |> subset(flags > 0), row.names = FALSE)
  cat("dry run, if every proposal were approved: flags", before, "->", after, "\n")
  if (any(bad)) { cat("NOT READY: fix the rows above and run verify again. No workbook written.\n"); quit(status = 1, save = "no") }
  path <- file.path(o$out, paste0(format(Sys.Date()), "_review.xlsx"))
  if (file.exists(path)) path <- file.path(o$out, paste0(format(Sys.time(), "%Y-%m-%d_%H%M%S"), "_review.xlsx"))
  write_review(rv, r, s, path); cat("READY FOR REVIEW:", path, "\n")
}

write_review <- function(rv, r, s, path) {
  wb <- openxlsx::createWorkbook()
  hd <- openxlsx::createStyle(fontColour = "#FFFFFF", fgFill = "#1F3864", textDecoration = "bold", wrapText = TRUE, valign = "center")
  band <- openxlsx::createStyle(fgFill = "#F2F2F2"); ed <- openxlsx::createStyle(fgFill = "#FFF2CC", border = "TopBottomLeftRight", borderColour = "#BFBFBF")
  wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  put <- function(sh, d, w) {
    if (!nrow(d)) d <- data.frame(note = "Nothing to show")
    openxlsx::addWorksheet(wb, sh); openxlsx::writeData(wb, sh, d, headerStyle = hd, withFilter = TRUE)
    openxlsx::addStyle(wb, sh, wrap, rows = 2:(nrow(d) + 1), cols = seq_along(d), gridExpand = TRUE, stack = TRUE)
    if (nrow(d) > 1) openxlsx::addStyle(wb, sh, band, rows = seq(3, nrow(d) + 1, 2), cols = seq_along(d), gridExpand = TRUE, stack = TRUE)
    openxlsx::freezePane(wb, sh, firstRow = TRUE); openxlsx::setColWidths(wb, sh, seq_along(d), rep_len(w, ncol(d)))
  }
  nc <- r$res$not_checked; rp <- check_repeats(s, r)
  put("README", data.frame(item = c("Data file", "Form", "Generated", "Surveys / flags", "How to approve", "How to override",
      "follow_up rows", "Not covered"),
    value = c(basename(s$data), basename(s$form), format(Sys.time(), "%Y-%m-%d %H:%M"), paste(nrow(r$data), "/", nrow(rv)),
      "Proposals come from an AI agent and are not applied until you write 'yes' in approve (yellow).",
      "Fill final_change_type (and final_new_value) to replace a proposal. For an 'other' text, use recode_other with the option in final_new_value.",
      "Need an answer from the field team. They stay pending until final_change_type is filled.",
      paste0(nrow(nc), " form expressions could not be evaluated (not_checked). Repeat-group flags are listed for manual correction; 'apply' does not edit repeat sheets."))), c(22, 110))
  put("review", rv, c(9, 38, 12, 22, 34, 22, 44, 20, 17, 18, 11, 48, 40, 12, 34, 10, 19, 18, 30))
  if (nrow(rv)) {
    k <- match(c("approve", "final_change_type", "final_new_value", "comment"), names(rv)); rw <- 2:(nrow(rv) + 1)
    openxlsx::addStyle(wb, "review", ed, rows = rw, cols = k, gridExpand = TRUE, stack = TRUE)
    openxlsx::freezePane(wb, "review", firstActiveRow = 2, firstActiveCol = 2)
    openxlsx::addWorksheet(wb, "lists", visible = FALSE); openxlsx::writeData(wb, "lists", data.frame(d = DECISIONS[1:5], a = c("yes", "no", NA, NA, NA)))
    suppressWarnings({
      openxlsx::dataValidation(wb, "review", cols = k[1], rows = rw, type = "list", value = "'lists'!$B$2:$B$3")
      openxlsx::dataValidation(wb, "review", cols = k[2], rows = rw, type = "list", value = "'lists'!$A$2:$A$6") })
  }
  fu <- rv[rv$proposed %in% "follow_up", c("flag_id", "uuid", "enumerator", "question", "old_value", "issue", "question_for_team")]
  if (nrow(fu)) { fu$answer_from_team <- ""; fu <- fu[order(fu$enumerator, fu$uuid), ] }
  put("follow_up", fu, c(9, 38, 12, 22, 20, 44, 50, 40))
  put("repeat_flags", rp$flags, c(18, 38, 10, 22, 18, 50, 20))
  put("not_checked", rbind(nc[c("question", "reason")], if (length(rp$notes)) data.frame(question = "(repeat)", reason = rp$notes)), c(28, 100))
  suppressWarnings(openxlsx::saveWorkbook(wb, path, overwrite = FALSE))
}

# ---- apply ------------------------------------------------------------------

cmd_apply <- function(o) {
  need(o, "review"); s <- load_state(o); r <- load_run(s); l <- r$log
  if (!file.exists(o$review)) die("file not found: ", o$review)
  v <- as.data.frame(readxl::read_excel(o$review, sheet = "review", col_types = "text"))
  k <- match(v$flag_id, l$flag_id)
  if (anyNA(k) || !identical(v$uuid, l$uuid[k])) die("the review file does not match this run")
  yes <- tolower(trimws(or(v$approve, ""))) %in% c("yes", "y", "sim", "s")
  own <- nz(v$final_change_type)
  logs <- list(); skipped <- character()
  for (i in seq_len(nrow(v))) {
    f <- l[k[i], ]
    if (own[i]) p <- list(decision = tolower(trimws(v$final_change_type[i])), new_value = v$final_new_value[i],
                          rationale = if (nz(v$comment[i])) v$comment[i] else "Reviewer decision")
    else if (yes[i] && !v$proposed[i] %in% "follow_up") p <- list(decision = v$proposed[i], new_value = v$proposed_new_value[i], rationale = v$rationale[i])
    else next
    if (own[i] && p$decision == "change_response" && nz(p$new_value)) {
      # a person may correct any type of answer; choice lists still apply
      t <- r$form$questions$base_type[match(f$question, r$form$questions$name)]
      e <- if (is.na(t)) "not an answer in the form" else if (t %in% c("select_one", "select_multiple")) value_ok(f$question, p$new_value, r)
           else if (t %in% c("integer", "decimal", "range") && is.na(suppressWarnings(as.numeric(p$new_value)))) "new value is not a number" else ""
      x <- if (nzchar(e)) list(bad = e) else list(edits = data.frame(question = f$question, new_value = p$new_value, change_type = "change_response"))
    } else if (own[i] && p$decision == "remove_survey") x <- list(edits = data.frame(question = f$question, new_value = NA_character_, change_type = "remove_survey"))
    else { p$confidence <- "high"; p$question_for_team <- ""; x <- expand(p, f, r) }
    if (!is.null(x$bad)) { skipped <- c(skipped, paste0(v$flag_id[i], ": ", x$bad)); next }
    e <- if (is.null(x$edits)) data.frame(question = f$question, new_value = NA_character_, change_type = "no_action") else x$edits
    logs[[length(logs) + 1]] <- as_log(f, e, p)
  }
  if (length(skipped)) die("fix these rows in the review file:\n  ", paste(skipped, collapse = "\n  "))
  if (!length(logs)) die("nothing approved: write 'yes' in the approve column or fill final_change_type")
  lg <- fix_old(do.call(rbind, logs), r); fx <- side_effects(lg, r)
  path <- file.path(o$out, paste0(format(Sys.time(), "%Y-%m-%d_%H%M%S"), "_clean_data.xlsx"))
  write_clean_data(fx$applied, path)
  cat("rows decided:", length(logs), "of", nrow(v), " still pending:", nrow(v) - length(logs), "\n")
  print(as.data.frame(table(apply_status = fx$applied$log$apply_status), responseName = "rows"), row.names = FALSE)
  cat("surveys:", nrow(r$data), "->", nrow(fx$applied$data), " flags:", nrow(r$res$flags), "->", nrow(fx$after$flags), "\n")
  if (nrow(fx$new)) { cat("NEW flags created by these changes:\n"); print(fx$new[c("uuid", "question", "check_id")], row.names = FALSE) }
  cat("written:", path, "\nThis file holds real data, including any personal data in the export.\n")
}

a <- commandArgs(TRUE)
cmds <- list(check = cmd_check, context = cmd_context, verify = cmd_verify, apply = cmd_apply)
if (!length(a) || !a[1] %in% names(cmds)) die("usage: kobo_validator.R check|context|verify|apply [--option value]")
cmds[[a[1]]](parse_args(a[-1]))
