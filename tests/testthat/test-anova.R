context("methods [anova]")

tol <- 1e-6

test_that("anova handles inestimable parameters in BTm GLMMs", {
    fl <- flatlizards
    fl$contests$rainy <- rep(c(0, 1), length.out = nrow(fl$contests))
    result <- rep(1, nrow(fl$contests))

    m_ref <- BTm(result, winner, loser,
                 ~ throat.PC1[..] + throat.PC3[..] + head.length[..] + (1 | ..),
                 data = fl, tol = 1e-4, sigma = 2)
    m_na <- BTm(result, winner, loser,
                ~ rainy + throat.PC1[..] + throat.PC3[..] + head.length[..] + (1 | ..),
                data = fl, tol = 1e-4, sigma = 2)

    a_ref <- anova(m_ref, test = "Chisq")
    a_na <- anova(m_na, test = "Chisq")

    expect_true(is.na(a_na["rainy", "Statistic"]))
    expect_true(is.na(a_na["rainy", "Df"]))
    expect_true(is.na(a_na["rainy", "P(>|Chi|)"]))
    expect_match(paste(attr(a_na, "heading"), collapse = "\n"),
                 "Test statistic unestimable for at least one term")

    terms_est <- c("throat.PC1[..]", "throat.PC3[..]", "head.length[..]")
    expect_equal(as.matrix(a_na[terms_est, ]),
                 as.matrix(a_ref[terms_est, ]),
                 tolerance = tol)

    # Partially aliased factor term (one level collinear, one estimable)
    fl$predictors$isA <- as.numeric(fl$predictors$throat.PC1 > 0)
    fl$predictors$grp3 <- factor(ifelse(fl$predictors$throat.PC1 > 0, "A",
                                        ifelse(fl$predictors$throat.PC3 > 0, "B", "C")))
    m_part <- BTm(result, winner, loser,
                  ~ isA[..] + grp3[..] + throat.PC3[..] + (1 | ..),
                  data = fl, tol = 1e-4, sigma = 2)
    a_part <- anova(m_part, test = "Chisq")
    expect_equal(a_part[c("isA[..]", "grp3[..]", "throat.PC3[..]"), "Df"],
                 c(1, 1, 1))
    expect_true(all(!is.na(a_part[c("isA[..]", "grp3[..]", "throat.PC3[..]"), "Statistic"])))
})

test_that("anova.BTmlist handles inestimable parameters", {
    fl <- flatlizards
    fl$contests$rainy <- rep(c(0, 1), length.out = nrow(fl$contests))
    result <- rep(1, nrow(fl$contests))

    m0 <- BTm(result, winner, loser,
              ~ throat.PC1[..] + (1 | ..),
              data = fl, tol = 1e-4, sigma = 2)
    m0_na <- BTm(result, winner, loser,
                 ~ rainy + throat.PC1[..] + (1 | ..),
                 data = fl, tol = 1e-4, sigma = 2)
    m1_na <- BTm(result, winner, loser,
                 ~ rainy + throat.PC1[..] + throat.PC3[..] + (1 | ..),
                 data = fl, tol = 1e-4, sigma = 2)
    m1 <- BTm(result, winner, loser,
              ~ throat.PC1[..] + throat.PC3[..] + (1 | ..),
              data = fl, tol = 1e-4, sigma = 2)

    expect_equal(as.matrix(anova(m0_na, m1_na, test = "Chisq")[2, ]),
                 as.matrix(anova(m0, m1, test = "Chisq")[2, ]),
                 tolerance = tol)

    # Adding an all-NA term (both model orders)
    a_add_na <- anova(m1, m1_na, test = "Chisq")
    expect_equal(a_add_na$Df, c(NA, 0))
    expect_true(all(is.na(a_add_na$Statistic)))
    expect_true(all(is.na(a_add_na$`P(>|Chi|)`)))

    a_add_na_rev <- anova(m1_na, m1, test = "Chisq")
    expect_equal(a_add_na_rev$Df, c(NA, 0))
    expect_true(all(is.na(a_add_na_rev$Statistic)))

    # Partially aliased factor term in model comparison
    fl$predictors$isA <- as.numeric(fl$predictors$throat.PC1 > 0)
    fl$predictors$grp3 <- factor(ifelse(fl$predictors$throat.PC1 > 0, "A",
                                        ifelse(fl$predictors$throat.PC3 > 0, "B", "C")))
    m_isA <- BTm(result, winner, loser, ~ isA[..] + (1 | ..),
                 data = fl, tol = 1e-4, sigma = 2)
    m_grp3 <- BTm(result, winner, loser, ~ isA[..] + grp3[..] + (1 | ..),
                  data = fl, tol = 1e-4, sigma = 2)
    a_comp <- anova(m_isA, m_grp3, test = "Chisq")
    expect_equal(a_comp$Df, c(NA, 1))
    expect_true(!is.na(a_comp$Statistic[2]))
})

test_that("vcov and varFix names match coef names in BTm GLMMs", {
    fl <- flatlizards
    fl$predictors$dup <- fl$predictors$throat.PC1 * 2
    result <- rep(1, nrow(fl$contests))

    m <- BTm(result, winner, loser,
             ~ throat.PC1[..] + dup[..] + throat.PC3[..] + (1 | ..),
             data = fl, tol = 1e-4, sigma = 2)
    est_names <- names(coef(m))[!is.na(coef(m))]
    expect_identical(rownames(m$varFix), est_names)
    expect_identical(colnames(m$varFix), est_names)
    expect_identical(rownames(vcov(m)), est_names)
    expect_identical(colnames(vcov(m)), est_names)

    # Single-column design matrix (ncol(setup$X) == 1)
    fl_sub <- fl
    fl_sub$predictors$throat.PC1[is.na(fl_sub$predictors$throat.PC1)] <- 0
    m_one <- BTm(result, winner, loser, ~ throat.PC1[..] + (1 | ..),
                 data = fl_sub, tol = 1e-4, sigma = 2)
    expect_identical(rownames(vcov(m_one)), names(coef(m_one)))
    expect_identical(colnames(vcov(m_one)), names(coef(m_one)))

    # sigma = 0 with aliased parameter in the middle
    m_s0 <- BTm(result, winner, loser,
                ~ throat.PC1[..] + dup[..] + throat.PC3[..] + (1 | ..),
                data = fl, sigma = 0, sigma.fixed = TRUE)
    expect_identical(rownames(vcov(m_s0)), est_names)
    expect_identical(colnames(vcov(m_s0)), est_names)
    expect_identical(rownames(summary(m_s0)$coefficients), est_names)
    expect_false(is.na(summary(m_s0)$coefficients["throat.PC3[..]", "Estimate"]))
    a_s0 <- anova(m_s0, test = "Chisq")
    expect_equal(a_s0[c("throat.PC1[..]", "throat.PC3[..]"), "Df"], c(1, 1))
    expect_true(all(!is.na(a_s0[c("throat.PC1[..]", "throat.PC3[..]"), "Statistic"])))
})
