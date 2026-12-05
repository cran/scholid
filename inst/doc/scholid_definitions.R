## ----forms overview, echo = FALSE---------------------------------------------
examples <- c(
    doi        = "10.1000/182",
    arxiv      = "2101.00001v1",
    bibcode    = "1998AJ....116.1009R",
    openalex   = "W2741809807",
    swhid      = "swh:1:cnt:94a9ed024d3859793618152ea559a168bbcbb5e2",
    ark        = "ark:/12148/btv1b8449691v",
    isni       = "0000000121032683",
    orcid      = "0000-0002-1825-0097",
    ror        = "01an7q238",
    rrid       = "RRID:AB_262044",
    uniprot    = "P12345",
    refseq     = "NM_001744.6",
    sra        = "SRR1553610",
    geo        = "GSE2553",
    bioproject = "PRJNA257197",
    assembly   = "GCF_000001405.40",
    isbn       = "9780306406157",
    issn       = "0317-8471",
    pmcid      = "PMC1234567",
    pmid       = "12345678"
)
# Stops the build if a type has no example.
stopifnot(setequal(names(examples), scholid::scholid_types()))
# No blank lines in this chunk: urlchecker reads the .Rmd with plain
# pandoc, and a blank line here puts later code fences out of step.
form <- function(type, as) {
    out <- tryCatch(
        scholid::format_scholid(examples[[type]], type, as),
        error = function(e) ""
    )
    if (nzchar(out)) paste0("`", out, "`") else ""
}
types <- scholid::scholid_types()
knitr::kable(data.frame(
    Type  = paste0("`", types, "`"),
    URL   = vapply(types, form, character(1), as = "url"),
    CURIE = vapply(types, form, character(1), as = "curie"),
    DOI   = vapply(types, form, character(1), as = "doi"),
    row.names = NULL
))

