# Lineage forms written by bugsigdb.org's export, as fixed inline fixtures.
# Since late 2025 the domain is d__ and the kingdom k__; before that the
# lineage started at the kingdom (k__Bacillati|p__...), from March to July
# 2025 it was k__Bacteria|k__Bacillati|p__..., and before March 2025
# k__Bacteria|p__.... Viruses have no domain, some eukaryotes no kingdom, and
# a subfamily is written with the species prefix s__.

lin <- list(
    # current form
    bact = c("d__Bacteria|k__Bacillati|p__Bacillota|c__Clostridia|o__Lachnospirales|f__Lachnospiraceae|g__Anaerostipes|s__Anaerostipes hadrus",
             "2|1783272|1239|186801|3085636|186803|207244|649756"),
    # virus: no domain, no order
    virus = c("k__Heunggongvirae|p__Uroviricota|c__Caudoviricetes|f__Peduoviridae|g__Valbvirus|s__Valbvirus ValB1MD2",
              "2731360|2731618|2731619|2946167|2948942|2956629"),
    # virus with a subfamily written as s__
    virsub = c("k__Heunggongvirae|p__Uroviricota|c__Caudoviricetes|o__Crassvirales|f__Intestiviridae|s__Crudevirinae|g__Carjivirus|s__Carjivirus communis",
               "2731360|2731618|2731619|1978007|2942964|2942972|2948652|2955582"),
    # eukaryote with no kingdom, and a subfamily written as s__
    euk = c("d__Eukaryota|p__Euglenozoa|c__Kinetoplastea|o__Trypanosomatida|f__Trypanosomatidae|s__Leishmaniinae|g__Leishmania",
            "2759|33682|5653|2704949|5654|1286322|5658"),
    # July 2025 to late 2025: no domain
    old = c("k__Bacillati|p__Bacillota|c__Clostridia|o__Lachnospirales|f__Lachnospiraceae|g__Anaerostipes|s__Anaerostipes hadrus",
            "1783272|1239|186801|3085636|186803|207244|649756"),
    # March to July 2025: domain written as k__
    oldkk = c("k__Bacteria|k__Bacillati|p__Bacillota|c__Clostridia|o__Lachnospirales|f__Lachnospiraceae|g__Anaerostipes|s__Anaerostipes hadrus",
              "2|1783272|1239|186801|3085636|186803|207244|649756"),
    # before March 2025: domain written as k__, no kingdom
    oldest = c("k__Bacteria|p__Firmicutes|c__Clostridia|o__Eubacteriales|f__Lachnospiraceae|g__Anaerostipes|s__Anaerostipes hadrus",
               "2|1239|186801|186802|186803|207244|649756")
)

# One signature per lineage, plus one holding all of them
sigDF <- function(lin)
{
    n <- length(lin) + 1
    df <- data.frame(Study = "Study 1",
                     Experiment = "Experiment 1",
                     `Signature page name` = paste("Signature", seq_len(n)),
                     Condition = "c", `Group 1 name` = "a", `Group 0 name` = "b",
                     `Abundance in Group 1` = "increased",
                     check.names = FALSE)
    mp <- unname(vapply(lin, `[`, character(1), 1))
    id <- unname(vapply(lin, `[`, character(1), 2))
    df[["MetaPhlAn taxon names"]] <- c(as.list(mp), list(mp))
    df[["NCBI Taxonomy IDs"]] <- c(as.list(id), list(id))
    df
}

df <- sigDF(lin)
nms <- c(names(lin), "all")
tips <- function(s) vapply(s, function(x) paste(bugsigdbr:::.getTip(x), collapse = ","),
                           character(1), USE.NAMES = FALSE)

test_that("d__ is read as the domain rank", {
    s <- getSignatures(df, tax.id.type = "metaphlan", tax.level = "domain",
                       exact.tax.level = FALSE, min.size = 0)
    expect_equal(tips(s)[1:7], c("d__Bacteria", "", "", "d__Eukaryota",
                                 "", "d__Bacteria", "d__Bacteria"))
    s <- getSignatures(df, tax.id.type = "taxname", tax.level = "domain",
                       exact.tax.level = FALSE)
    expect_setequal(s[[length(s)]], c("Bacteria", "Eukaryota"))
    s <- getSignatures(df, tax.id.type = "ncbi", tax.level = "domain",
                       exact.tax.level = FALSE)
    expect_setequal(s[[length(s)]], c("2", "2759"))

    # a domain alone is a domain-level taxon
    d <- sigDF(list(c("d__Bacteria", "2")))
    expect_equal(getSignatures(d, tax.level = "domain")[[1]], "2")
    expect_length(getSignatures(d, tax.level = "kingdom", min.size = 0)[[1]], 0)
})

test_that("rolling up to genus works for every lineage form", {
    genus <- c(bact = "Anaerostipes", virus = "Valbvirus", virsub = "Carjivirus",
               euk = "Leishmania", old = "Anaerostipes", oldkk = "Anaerostipes",
               oldest = "Anaerostipes")
    s <- getSignatures(df, tax.id.type = "taxname", tax.level = "genus",
                       exact.tax.level = FALSE)
    expect_equal(unname(unlist(s[seq_along(lin)])), unname(genus))
    expect_setequal(s[[length(s)]], unique(genus))

    s <- getSignatures(df, tax.id.type = "ncbi", tax.level = "genus",
                       exact.tax.level = FALSE)
    expect_equal(unname(unlist(s[seq_along(lin)])),
                 c("207244", "2948942", "2948652", "5658",
                   "207244", "207244", "207244"))

    s <- getSignatures(df, tax.id.type = "metaphlan", tax.level = "genus",
                       exact.tax.level = FALSE)
    expect_equal(s[[1]], sub("\\|s__[^|]*$", "", lin$bact[1]))
    expect_equal(s[[3]], sub("\\|s__[^|]*$", "", lin$virsub[1]))
})

test_that("rolling up to kingdom and family uses the rank, not the position", {
    s <- getSignatures(df, tax.id.type = "taxname", tax.level = "kingdom",
                       exact.tax.level = FALSE, min.size = 0)
    # no kingdom in the eukaryote and the oldest form
    expect_equal(tips(s)[1:7], c("Bacillati", "Heunggongvirae", "Heunggongvirae",
                                 "", "Bacillati", "Bacillati", ""))
    s <- getSignatures(df, tax.id.type = "taxname", tax.level = "family",
                       exact.tax.level = FALSE)
    expect_setequal(s[[length(s)]], c("Lachnospiraceae", "Peduoviridae",
                                      "Intestiviridae", "Trypanosomatidae"))
})

test_that("a subfamily written as s__ is not taken for the species", {
    s <- getSignatures(df, tax.id.type = "taxname", tax.level = "species")
    expect_false(any(c("Crudevirinae", "Leishmaniinae") %in% unlist(s)))
    expect_true("Carjivirus communis" %in% s[[length(s)]])

    # rolling a strain up to species picks the species, after the subfamily
    strain <- paste0(lin$virsub[1], "|t__Carjivirus communis X")
    expect_equal(extractTaxLevel(strain, tax.id.type = "taxname",
                                 tax.level = "species", exact.tax.level = FALSE),
                 "Carjivirus communis")
})

test_that("a lineage with no element at the rank is dropped when rolling up", {
    d <- sigDF(list(c("d__Bacteria|s__bacterium XYZ", "2|12345"),
                    c("k__Heunggongvirae|p__Uroviricota|c__Caudoviricetes|s__Cardingvirinae",
                      "2731360|2731618|2731619|3700660")))
    for (it in c("ncbi", "metaphlan", "taxname"))
        expect_equal(unname(lengths(getSignatures(d, tax.id.type = it, tax.level = "genus",
                                                  exact.tax.level = FALSE, min.size = 0))),
                     c(0, 0, 0))
    expect_length(extractTaxLevel(d[["MetaPhlAn taxon names"]][[3]],
                                  tax.level = "genus", exact.tax.level = FALSE), 0)
})

test_that("exact.tax.level = TRUE keeps only tips at the rank", {
    s <- getSignatures(df, tax.id.type = "taxname", tax.level = "genus")
    expect_equal(s[[length(s)]], "Leishmania")
    s <- getSignatures(df, tax.id.type = "taxname", tax.level = "species")
    expect_setequal(s[[length(s)]], c("Anaerostipes hadrus", "Valbvirus ValB1MD2",
                                      "Carjivirus communis"))
})

test_that("extractTaxLevel reads old and current forms alike", {
    sig <- vapply(lin, `[`, character(1), 1)
    s <- extractTaxLevel(sig, tax.id.type = "taxname", tax.level = "domain",
                         exact.tax.level = FALSE)
    expect_equal(unname(s), c("Bacteria", "Eukaryota", "Bacteria", "Bacteria"))
    s <- extractTaxLevel(sig, tax.id.type = "taxname", tax.level = "genus",
                         exact.tax.level = FALSE)
    expect_equal(unname(s), c("Anaerostipes", "Valbvirus", "Carjivirus",
                              "Leishmania", rep("Anaerostipes", 3)))
})

test_that("empty entries in the export are dropped and the ID lists stay aligned", {
    csv <- tempfile(fileext = ".csv")
    rds <- tempfile(fileext = ".rds")
    on.exit(unlink(c(csv, rds)))
    q <- function(x) paste0('"', x, '"')
    writeLines(c(
        "# BugSigDB test, License: CC BY 4.0",
        paste(q(c("Study", "Experiment", "Signature page name", "Condition",
                  "Group 1 name", "Group 0 name", "Abundance in Group 1",
                  "MetaPhlAn taxon names", "NCBI Taxonomy IDs")), collapse = ","),
        paste(q(c("Study 1", "Experiment 1", "Signature 1", "c", "a", "b", "increased",
                  paste0(",", lin$bact[1], ",,", lin$virus[1], ","),
                  paste0(";", lin$bact[2], ";;", lin$virus[2], ";"))), collapse = ",")),
        csv)
    expect_true(bugsigdbr:::.getdf(csv, rds))
    d <- readRDS(rds)
    expect_equal(d[["MetaPhlAn taxon names"]][[1]], c(lin$bact[1], lin$virus[1]))
    expect_equal(d[["NCBI Taxonomy IDs"]][[1]], c(lin$bact[2], lin$virus[2]))
    expect_equal(getSignatures(d, tax.level = "genus", exact.tax.level = FALSE)[[1]],
                 c("207244", "2948942"))
})

test_that("getSignatures drops empty entries it is given", {
    # a data.frame built from the CSV without importBugSigDB()
    d <- sigDF(list(lin$bact))[1, ]
    d[["MetaPhlAn taxon names"]] <- list(c("", lin$bact[1], ""))
    d[["NCBI Taxonomy IDs"]] <- list(c("", lin$bact[2], ""))
    for (tl in c("mixed", "genus")) {
        expect_equal(getSignatures(d, tax.level = tl, exact.tax.level = tl == "mixed")[[1]],
                     if (tl == "mixed") "649756" else "207244")
        expect_equal(getSignatures(d, tax.id.type = "taxname", tax.level = tl,
                                   exact.tax.level = tl == "mixed")[[1]],
                     if (tl == "mixed") "Anaerostipes hadrus" else "Anaerostipes")
    }
    expect_equal(getSignatures(d, tax.id.type = "metaphlan")[[1]], lin$bact[1])
})
