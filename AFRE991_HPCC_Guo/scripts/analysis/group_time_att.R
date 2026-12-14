# 1. Line up the calendar months for each regression --------------------------
# A positive g is the household's first treated month. Zero means untreated
# through December 2021. Drop unclassified households for this income rule.
make_panel <- function(data, model, outcome) {
  # model and outcome are names. For example, .data[[model]] reads
  # g_low130 in the federal model and g_state_income in the state model.
  x <- data %>%
    transmute(hh_id, state, t, g = .data[[model]], value = .data[[outcome]]) %>%
    filter(!is.na(g))

  people <- distinct(x, hh_id, state, g)
  stopifnot(!anyDuplicated(people$hh_id))
  # match() finds the household row and t gives the month column. cbind()
  # pairs those positions to fill y. A month with no record stays NA.
  y <- matrix(NA_real_, nrow(people), 48L)
  y[cbind(match(x$hh_id, people$hh_id), x$t)] <- x$value

  # A cohort is a group of households with the same first treated month.
  # Six months before rollout give five changes, from −6 to −5 up to
  # −2 to −1.
  cohorts <- sort(unique(people$g[people$g > 0L]))
  # crossing() pairs each launch month with each event month. Use the
  # previous month before rollout and hold the baseline at g − 1 after
  # rollout. Drop any comparison that needs a month outside 2018–2021.
  dates <- crossing(g = cohorts, event = -5:20) %>%
    mutate(t = g + event, base = if_else(event < 0L, t - 1L, g - 1L)) %>%
    filter(base >= 1L, t <= 48L)

  # distinct() counts a treated household only once if it has a usable
  # outcome in the window. Keep these weights fixed even if fewer households
  # are observed on both dates of a particular comparison.
  weights <- x %>%
    filter(g > 0L, between(t - g, -6L, 20L), is.finite(value)) %>%
    distinct(hh_id, state, g) %>%
    count(state, g, name = "treated_n")
  list(people = people, y = y, dates = dates, weights = weights)
}

# Fill a second matrix by state and month. The state abbreviations are
# row names, so orders[state, base] looks up the baseline policy for each
# household in the comparison.
policy2 <- df %>% distinct(state, t, stay_home)
stopifnot(!anyDuplicated(policy2[c("state", "t")]))
state_ids <- sort(unique(policy2$state))
orders <- matrix(NA_real_, length(state_ids), 48, dimnames = list(state_ids, NULL))
orders[cbind(match(policy2$state, state_ids), policy2$t)] <- policy2$stay_home
stopifnot(!anyNA(orders))


# 2. Estimate each group-time effect with Sant'Anna and Zhao's DRDID ----------
# For example, under the federal rule New York launched in April 2019
# (g = 16). For July (t = 19), compare the change since March (base = 15)
# with the change for controls over the same months. A Michigan household
# treated in 2020 cannot be a control in this comparison.
fit_pairs <- function(panel) {
  people <- panel$people
  dates <- panel$dates
  y <- panel$y
  # Track distinct observations for the table, state contributions for inference
  # and one record of sample counts for each cohort and month.
  used <- matrix(FALSE, nrow(y), ncol(y))
  scores <- matrix(0, length(state_ids), nrow(dates), dimnames = list(state_ids, NULL))
  audit <- vector("list", nrow(dates))

  # Each pass checks whether one ATT(g,t) can be estimated.
  for (j in seq_len(nrow(dates))) {
    g <- dates$g[j]
    t <- dates$t[j]
    base <- dates$base[j]

    # which() returns the rows for this cohort or the never-treated group
    # with an outcome on both dates. Missing other months is fine.
    rows <- which((people$g == g | people$g == 0L) &
                    is.finite(y[, base]) & is.finite(y[, t]))
    state <- people$state[rows]
    is_treated <- as.integer(people$g[rows] == g)

    # Use the same dates for both groups and take changes within households.
    # For stay-at-home orders, keep the initial value and the change. An
    # order that starts between the two dates gives history "0 1".
    before <- orders[state, base]
    change <- orders[state, t] - before
    history <- paste(before, change)
    tr <- unique(history[is_treated == 1L])
    co <- unique(history[is_treated == 0L])

    # Check that each history observed for treated households also occurs
    # among controls. Keep only controls with those histories. If one is
    # missing, record the counts and let next skip this pair.
    ok <- length(tr) > 0L && all(tr %in% co)
    keep <- history %in% tr
    audit[[j]] <- tibble(treated = sum(is_treated), controls_available = sum(is_treated == 0L),
                          controls_used = if (ok) sum(keep & is_treated == 0L) else 0L,
                          status = if (ok) "Estimated" else "Insufficient support", att = NA_real_)
    if (!ok) next

    rows <- rows[keep]
    D <- is_treated[keep]
    stopifnot(sum(D) == audit[[j]]$treated, sum(D == 0L) == audit[[j]]$controls_used,
              any(D == 0L))
    # X holds the intercept and the two policy controls.
    X <- cbind(intercept = 1, before = before[keep], change = change[keep])
    # If no order applies, both policy columns are zero. qr() identifies
    # which columns add information. Keep those columns in X.
    q <- qr(X)
    X <- X[, q$pivot[seq_len(q$rank)], drop = FALSE]

    # Pass both outcomes for the same households to DRDID. D is 1 for
    # the cohort and 0 for controls. The package fits a propensity score
    # and an outcome regression. inffunc returns each household's contribution
    # for the standard error.
    fit <- DRDID::drdid_imp_panel(y1 = y[rows, t], y0 = y[rows, base], D = D,
                                  covariates = X, inffunc = TRUE)
    if (fit$ps.flag == 2L || !is.finite(fit$ATT) || any(!is.finite(fit$att.inf.func))) {
      stop("Check the DRDID fit for cohort ", g, " in period ", t)
    }
    audit[[j]]$att <- fit$ATT
    # Mark the two dates in used. Setting a cell to TRUE again does not
    # add another observation when several comparisons use the same baseline.
    if (t >= g) used[rows, c(base, t)] <- TRUE

    # Add the contributions within state and divide by the number of paired
    # households. Column j now gives each state's contribution to this ATT.
    by_state <- rowsum(matrix(fit$att.inf.func, ncol = 1), state[keep]) / length(rows)
    scores[rownames(by_state), j] <- by_state[, 1]
  }
  # Join the comparison dates to their sample counts in the same loop order.
  # sum(used) counts months and rowSums(used) > 0 identifies households.
  cells <- bind_cols(dates, list_rbind(audit))
  list(cells = cells, scores = scores, observations = sum(used),
       households = sum(rowSums(used) > 0L))
}


# 3. Combine the estimates with Callaway and Sant'Anna's did package ----------
# Combine the estimates only after all date pairs have been checked.
# Each state has one rollout date, so a state can enter one treated cohort.
aggregate_att <- function(panel, pairs) {
  keep <- is.finite(pairs$cells$att)
  cells <- pairs$cells[keep, ]
  post <- cells %>% filter(event >= 0L)
  # A very small cohort may have no valid pair after a nutrient restriction.
  # Restrict event and overall results to cohorts with an estimable post period.
  stopifnot(nrow(post) > 0, !anyDuplicated(panel$weights$state))
  keep <- keep & pairs$cells$g %in% post$g
  cells <- pairs$cells[keep, ]
  panel$weights <- filter(panel$weights, g %in% post$g)
  # A state that only supplies controls gets zero treated weight. Keep its
  # row because its households still affect the standard errors.
  roster <- tibble(state = sort(unique(panel$people$state))) %>%
    left_join(panel$weights, by = "state") %>%
    transmute(state, id = row_number(), period = 1L, g = replace_na(g, 0L),
              .w = replace_na(treated_n, 0L))
  n <- nrow(roster)

  # Pass the cohort, month and ATT for each usable pair to did in the same
  # order as the columns of scores. did averages the influence values over
  # the n states, so multiply the state totals by n first.
  params <- did::DIDparams(yname = "outcome", tname = "period", idname = "id",
                           gname = "g", data = as.data.frame(roster), n = n,
                           tlist = 1:48, glist = sort(unique(post$g)),
                           control_group = "nevertreated", panel = TRUE,
                           true_repeated_cross_sections = FALSE,
                           bstrap = FALSE, cband = FALSE, biters = 1999L)
  mp <- did::MP(group = cells$g, t = cells$t, att = cells$att, n = n,
                inffunc = n * pairs$scores[as.character(roster$state), keep, drop = FALSE],
                V_analytical = NULL, se = NULL, c = NULL, DIDparams = params)

  # For Table 2, weight each post-rollout ATT(g,t) by the size of cohort g.
  # A cohort with more observed months enters more times. For Figure 1,
  # dynamic groups the estimates by t − g and group averages within g.
  overall <- did::aggte(mp, type = "simple")
  event <- did::aggte(mp, type = "dynamic")
  cohort <- did::aggte(mp, type = "group")

  # Sum treated counts over states with the same launch date. Save these
  # cohort sizes alongside the estimates so the weights can be checked.
  sizes <- panel$weights %>% count(g, wt = treated_n, name = "weight")

  # Put the overall effect in the first column, then the event and cohort
  # effects. did::mboot() draws one multiplier per state in each of 1,999
  # draws. set.seed() makes the draws repeatable.
  influence <- cbind(overall$inf.function$simple.att, event$inf.function$dynamic.inf.func.e,
                     cohort$inf.function$selective.inf.func.g)
  stopifnot(max(abs(colMeans(influence))) < 1e-6)
  set.seed(991)
  se <- did::mboot(influence, params)$se
  stopifnot(is.finite(se[1]), se[1] > 0)

  # Test the five pre-rollout changes jointly. Compare the largest absolute
  # t statistic with the largest one in each bootstrap draw.
  pre <- which(event$egt < 0)
  stopifnot(length(pre) == 5L)
  set.seed(991)
  boot <- did::mboot(influence[, 1 + pre, drop = FALSE], params)
  statistic <- max(abs(event$att.egt[pre] / boot$se))
  # sweep() scales each column by its own uncertainty. apply(..., 1, max)
  # keeps the largest absolute value in each draw. Count draws at least
  # as large as the observed statistic to get the p-value.
  draws <- apply(abs(sweep(boot$bres, 2, sqrt(n) * boot$se, "/")), 1, max)
  pre_p <- (1 + sum(draws >= statistic))/(1 + length(draws))

  # Use estimate ± 1.96 × SE for a pointwise 95% interval. The positions
  # below follow the same column order as influence.
  interval <- function(estimate, se) {
    tibble(estimate, se, lower = estimate - qnorm(.975) * se, upper = estimate + qnorm(.975) * se)
  }
  list(
    contributions = tibble(state = roster$state, influence = influence[, 1]),
    overall = interval(overall$overall.att, se[1]) %>%
      mutate(p = 2 * pnorm(-abs(estimate / se)), observations = pairs$observations,
             households = pairs$households, states = n, cohorts = n_distinct(post$g),
             comparisons = nrow(post), joint_pre_p = pre_p,
             planned = sum(panel$dates$event >= 0)),
    event = interval(event$att.egt, se[1 + seq_along(event$egt)]) %>%
      mutate(event = event$egt, cohorts = as.integer(table(cells$event))),
    cohort = interval(cohort$att.egt, tail(se, length(cohort$egt))) %>%
      mutate(g = cohort$egt, rollout = format(calendar[g], "%Y-%m")) %>%
      left_join(sizes, by = "g"),
    audit = pairs$cells %>% left_join(sizes, by = "g")
  )
}


# 4. Repeat for both income definitions and all outcomes ------------------
# Construct the panel separately for each outcome because missing values differ.
estimate_one <- function(model, outcome, data) {
  message(model, "  |  ", outcome)
  panel <- make_panel(data, model, outcome)
  pairs <- fit_pairs(panel)
  result <- aggregate_att(panel, pairs)
  map(result, ~ mutate(.x, model = .env$model, outcome = .env$outcome, .before = 1))
}


# expand_grid() pairs every outcome with both rules. pmap() runs one
# regression per row. list_transpose() puts all the overall results in
# one list, all the event results in another, and so on.
estimate_set <- function(data, variables) {
  plan <- expand_grid(model = models, outcome = variables)
  pmap(plan, estimate_one, data = data) %>%
    list_transpose(simplify = FALSE) %>%
    map(list_rbind)
}
