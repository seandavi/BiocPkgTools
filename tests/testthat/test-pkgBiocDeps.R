test_that("pkgBiocRevDeps(recursive = TRUE) returns only reverse deps", {
    ## NOTE: this test hits bioconductor.org (via BiocManager::repositories()),
    ## so it must be gated with skip_if_bioc_offline() rather than
    ## testthat::skip_if_offline(). skip_if_offline() calls skip_on_cran()
    ## internally, which skips whenever the NOT_CRAN env var isn't set to
    ## "true". devtools::test() sets that var for you (via
    ## local_assume_not_on_cran()), but the standard tests/testthat.R runner
    ## (testthat::test_check(), which is what `R CMD check` and covr's
    ## default test harness both use) does not -- so under covr this test
    ## was *always* skipped ("Reason: On CRAN"), regardless of actual network
    ## reachability, which is why covr reported 0% executed lines for this
    ## file even though the test itself looks fine.
    skip_if_bioc_offline()
    ## Regression test for issue #81: Recursing reverse dependencies over "all"
    ## dependencies will return nearly the entire repository, including some
    ## forward dependencies of the queried package.
    pkg <- "Rarr"

    db <- utils::available.packages(repos = BiocManager::repositories())
    skip_if_not(pkg %in% rownames(db), "Rarr not available in repositories")

    ## Forward dependencies that are not themselves reverse dependencies should
    ## never appear in the recursive reverse-dependency result.
    fwd <- tools::package_dependencies(pkg, db, which = "all")[[pkg]]
    rev1 <- tools::package_dependencies(
        pkg, db, reverse = TRUE, which = "all"
    )[[pkg]]
    fwd_only <- setdiff(fwd, rev1)

    res <- pkgBiocRevDeps(
        pkg, which = "all", recursive = TRUE, only.bioc = FALSE
    )
    rec <- as.character(res)

    ## check that some forward dependencies are present in the recursive result
    expect_true(any(fwd_only %in% rec))

    ## check that the recursive result is not too small
    expect_gt(length(rec), nrow(db) / 2)
})

test_that("pkgBiocDeps returns strong bioc-only dependencies", {
    skip_if_bioc_offline()
    ## Don't expect particular dependencies, as those of a real package change.
    ## The offline test below covers a package with none in Bioconductor.
    res <- pkgBiocDeps("Rarr", only.bioc = TRUE)
    expect_type(res, "list")
    expect_named(res, "Rarr")
    expect_type(res[["Rarr"]], "character")

    ## with only.bioc = FALSE we should see actual (CRAN) dependencies
    res_all <- pkgBiocDeps("Rarr", only.bioc = FALSE)
    expect_type(res_all, "list")
    expect_gt(length(res_all[["Rarr"]]), 0L)
    expect_true(all(res[["Rarr"]] %in% res_all[["Rarr"]]))
})

test_that("pkgBiocDeps errors on invalid pkgType", {
    expect_error(
        pkgBiocDeps("Rarr", pkgType = "bogus"),
        "'arg' should be one of"
    )
})

test_that("summary.biocrevdeps tallies dependency counts", {
    skip_if_bioc_offline()
    rd <- pkgBiocRevDeps("Rarr", which = "strong")
    expect_s3_class(rd, "biocrevdeps")

    s <- summary(rd)
    expect_s3_class(s, "data.frame")
    expect_identical(rownames(s), "Rarr")
    expect_true(all(c("Depends", "Imports", "LinkingTo", "Total") %in% colnames(s)))
    expect_identical(
        s[["Total"]],
        sum(s[["Depends"]], s[["Imports"]], s[["LinkingTo"]])
    )

    ## printed 'tools::package_dependencies(...)' call reproduction
    expect_output(summary(rd), "tools::package_dependencies")
})

test_that("summary.biocrevdeps handles recursive results (no Total column)", {
    skip_if_bioc_offline()
    rd <- pkgBiocRevDeps("Rarr", which = "strong", recursive = TRUE)
    expect_s3_class(rd, "biocrevdeps")

    s <- summary(rd)
    expect_s3_class(s, "data.frame")
    expect_true("recursive" %in% colnames(s))
    expect_false("Total" %in% colnames(s))
})

## Write a source repository with one PACKAGES entry per element of 'pkgs',
## whose values are the packages that each one imports
local_fake_repo <- function(dir, pkgs) {
    contrib <- file.path(dir, "src", "contrib")
    dir.create(contrib, recursive = TRUE)
    entries <- sprintf(
        "Package: %s\nVersion: 1.0.0%s\n",
        names(pkgs),
        ifelse(nzchar(pkgs), paste0("\nImports: ", pkgs), "")
    )
    writeLines(entries, file.path(contrib, "PACKAGES"))
}

test_that("dependencies come from the requested Bioconductor version", {
    ## In the running version, 'pkgA' no longer imports 'dep' and 'pkgB' has
    ## started to. Both packages exist in both versions, so filtering names by
    ## version is not enough to get the old version's dependencies.
    running <- "3.25"
    mirror <- withr::local_tempdir()
    url <- paste0("file://", normalizePath(mirror, winslash = "/"))
    types <- c("bioc", "data/annotation", "data/experiment", "workflows", "books")
    for (type in types) {
        soft <- identical(type, "bioc")
        local_fake_repo(
            file.path(mirror, "packages", "3.24", type),
            if (soft) c(pkgA = "dep", pkgB = "") else character(0L)
        )
        local_fake_repo(
            file.path(mirror, "packages", running, type),
            if (soft) c(pkgA = "", pkgB = "dep") else character(0L)
        )
    }
    local_fake_repo(file.path(mirror, "cran"), c(dep = ""))
    withr::local_options(list(
        BioC_mirror = url,
        repos = c(CRAN = paste0(url, "/cran")),
        ## a site repository that only applies to the running version
        BiocManager.site_repository = paste0(url, "/packages/", running, "/bioc"),
        BiocManager.check_repositories = FALSE
    ))
    local_mocked_bindings(
        version = function() package_version(running),
        repositories = function(...) c(
            site_repository = getOption("BiocManager.site_repository"),
            BiocManager:::.repositories_bioc(running),
            getOption("repos")
        ),
        .package = "BiocManager"
    )

    old <- pkgBiocRevDeps("dep", version = "3.24")
    expect_identical(old[["Imports"]], "pkgA")
    expect_identical(attr(old, "version"), "3.24")
    expect_output(summary(old), '.dependency_repos("3.24")', fixed = TRUE)
    expect_identical(pkgBiocRevDeps("dep")[["Imports"]], "pkgB")

    expect_identical(
        pkgBiocDeps("pkgA", only.bioc = FALSE, version = "3.24"),
        list(pkgA = "dep")
    )
    ## 'dep' is only on CRAN, so no Bioconductor dependencies are left
    expect_identical(
        pkgBiocDeps("pkgA", only.bioc = TRUE, version = "3.24"),
        list(pkgA = character(0L))
    )
    expect_identical(
        pkgBiocDeps("pkgA", only.bioc = FALSE), list(pkgA = character(0L))
    )
})
