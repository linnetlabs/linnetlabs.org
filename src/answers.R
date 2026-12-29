# Fills the question list of the home page: runs example studies of the Explorer and keeps the
# sentences and figures it gives. The data come with the tests of linnetIO, and all are made up.
#   Rscript src/answers.R <linnetIO source folder> [library folder with linnetIO]
a <- commandArgs(TRUE); src <- normalizePath(a[1L]); if (length(a) > 1L) .libPaths(c(normalizePath(a[2L]), .libPaths()))
suppressMessages({library(testthat); library(ggplot2); library(linnetIO)}); options(linnetIO.cite = FALSE); Sys.setenv(NOT_CRAN = "true")
for (f in c("helper-app.R", "helper-guide.R")) sys.source(file.path(src, "tests/testthat", f), envir = globalenv())
app <- explorer_app(); dir.create("docs/assets/answers", FALSE, TRUE); dir.create("data", FALSE)
draw <- function(p, id, w, h) { f <- paste0("assets/answers/", id, ".png"); suppressWarnings(suppressMessages(ggsave(file.path("docs", f), p, width = w, height = h, dpi = 200, device = ragg::agg_png, bg = "white"))); list(file = f, width = w * 200, height = h * 200) }
flat <- function(x) gsub("\\s+", " ", paste(unlist(x), collapse = " "))
study <- function(id, case, ask, who, run) {
  w <- guide_case(case); b <- app$guide_brief(w$g, w$ctx, w$done, w$plan); lab <- app$plan_labels(w$g, w$ctx); done <- Filter(function(k) !is.null(k$obj) && isTRUE(app$step_wanted(k$step, w$done)) && !isTRUE(k$step$optional), w$done)
  k <- Filter(function(x) !is.null(x$plot), app$guide_onepage(w$g, w$ctx, w$plan, done, function(r, s) app$report_part(r, s$title, lab, s$note)))[[1L]]; h <- if (is.null(k$height)) 3.2 else k$height
  list(id = id, goal = app$GUIDE_GOALS[[id]]$label, ask = ask, who = who, answer = lapply(b$answer, flat), rows = lapply(b$rows, function(r) list(label = r$label, text = flat(r$text))), alt = if (is.null(k$alt)) "" else flat(k$alt), figure = draw(k$plot, id, 6.5, h), run = as.list(run))
}
planned <- function(id, ask, who, run) {
  d <- app$POWER_DESIGNS$t_test; r <- app$run_power(d, app$collect_power_vals(d, list())); p <- if (is.function(r$figure)) r$figure() else r$figure; need <- function(d) as.integer(plan_ttest(d = d, power = 0.8)$n_per_unit)
  list(id = id, goal = app$GUIDE_GOALS$size$label, ask = ask, who = who, answer = list(flat(write_up(plan_ttest(d = 0.5, power = 0.8))$answer)), alt = "The number of people needed falls steeply as the difference to be found grows.", figure = draw(p, id, 6.5, 3.6), run = as.list(run), rows = list(
    list(label = "What it rests on", text = "An 80% chance of finding the difference if it is there, with a test at the .05 level."),
    list(label = "If the difference is not medium", text = sprintf("A small one takes %d people in each group. A large one takes %d.", need(0.2), need(0.8)))))
}
person <- function(id, ask, who, run) {
  x <- ipip_neo_sample; r <- app$ipip_run(x, is_demo = TRUE); s <- if (is.data.frame(r)) r else r$scores
  v <- app$ipip_verdict_text(s, TRUE); b <- do.call(rbind, strsplit(regmatches(v, gregexpr("(Neuroticism|Extraversion|Openness|Agreeableness|Conscientiousness) +[0-9.]+", v))[[1L]], " +")); b <- b[order(-as.numeric(b[, 2L])), ]
  list(id = id, goal = app$GUIDE_GOALS$person$label, ask = ask, who = who, answer = list(sprintf("Of the five broad traits, %s is highest on average and %s is lowest: %s against %s, on a scale from 1 to 5.", b[1L, 1L], b[5L, 1L], b[1L, 2L], b[5L, 2L])), alt = "The average and the spread of each of the five broad traits.", figure = draw(app$ipip_domain_plot(s), id, 6.5, 3.4), run = as.list(run), rows = list(
    list(label = "What you get", text = "A score from 1 to 5 for each of 5 broad traits and 30 narrower ones, from the 120 public questions of the IPIP-NEO-120."),
    list(label = "What it does not show", text = "How a person compares with others. The scores are plain averages of the answers. They are no diagnosis and say nothing about who fits a job.")))
}
all <- list(
  study("differ", "first_score", "Does the training improve skills?", "80 people, half of them on a waiting list", c("factorial_anova", "compare_groups")),
  study("change", "three_times", "Does stress go down after the workshop, and does it stay down?", "60 people, asked three times", c("repeated_anova", "compare_groups")),
  study("relate", "link", "Do satisfied people think less about leaving?", "149 answers to a staff survey", c("correlation", "cor_table")),
  study("predict", "who_quits", "Does stress predict who quits?", "150 people, a year later", c("logistic_regression", "regression")),
  study("why", "in_between", "Do people with burnout want to leave because they are less satisfied?", "149 answers to a staff survey", c("mediation", "interpret_mediation")),
  study("when", "buffer", "Does a high workload strain people less when they have support?", "240 people", c("moderation", "simple_slopes")),
  study("scale", "known_questions", "Do these seven questions measure satisfaction and burnout?", "149 answers to a staff survey", c("cfa", "reliability")),
  study("agree", "raters", "Do two raters give the same scores?", "60 work samples", c("rater_agreement", "agreement")),
  study("hire", "hiring", "Do hiring rates differ, and does the test predict performance?", "300 applicants", c("adverse_impact", "correlation")),
  study("describe", "who_answered", "Who answered the survey, and how satisfied are they?", "149 answers to a staff survey", c("describe_variables", "frequencies")),
  study("fit", "match", "Does strain depend on a match between workload and support?", "240 people", c("congruence", "interpret_congruence")),
  study("pool", "studies", "What do ten studies show together?", "10 studies", "meta_analyze"),
  planned("plan", "How many people does a study of two groups need?", "it has not started yet", c("plan_ttest", "plan_study")),
  person("person", "What are these people like?", "made-up answers to 120 questions about personality", c("score_ipip_neo", "ipip_facets"))
)
# The figure of linnetIO on the home page.
w <- guide_case("match"); fit <- with(list(survey = w$df), congruence(survey, outcome = strain, x = workload, y = support)); home <- draw(autoplot(fit, which = "surface"), "surface", 5.4, 4.6)
jsonlite::write_json(all, "data/answers.json", auto_unbox = TRUE, pretty = TRUE)
for (k in all) cat("##", k$id, "|", k$goal, "|", k$figure$height, "\n  ", paste(unlist(k$answer), collapse = " / "), "\n  ", if (length(k$rows)) paste(vapply(k$rows, function(r) paste0(r$label, " ", substr(r$text, 1, 90)), ""), collapse = " || "), "\n")
cat("goals:", names(app$GUIDE_GOALS), "\nsurface", home$height, "| functions for personality:", ls(app, pattern = "ipip|profil|person"), "\n")
