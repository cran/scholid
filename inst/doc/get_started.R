## ----install, eval = FALSE----------------------------------------------------
# install.packages("scholid")

## ----scholid types, eval = TRUE-----------------------------------------------
scholid::scholid_types()

## ----check if DOI-------------------------------------------------------------
x <- c(
    "10.1000/182",
    "not a doi",
    NA
)
scholid::is_scholid(
    x    = x,
    type = "doi"
)

## ----normalize DOI------------------------------------------------------------
x <- c(
  "https://doi.org/10.1000/182.",
  "doi:10.1000/182",
  " 10.1000/182 "
)
scholid::normalize_scholid(
    x    = x, 
    type = "doi"
)

## ----normalize ORCID----------------------------------------------------------
x <- c(
  "https://orcid.org/0000-0002-1825-0097",
  "0000000218250097"
)
scholid::normalize_scholid(
    x    = x,
    type = "orcid"
)

## ----key ISBN-----------------------------------------------------------------
x <- c(
  "0306406152",
  "ISBN 978-0-306-40615-7",
  "0-8044-2957-X",
  "9780804429573"
)
keys <- scholid::scholid_key(
    x    = x,
    type = "isbn"
)
keys
x[!duplicated(keys)]

## ----key arXiv and DOI--------------------------------------------------------
scholid::scholid_key(
    x    = c("2101.00001v1", "arXiv:2101.00001v2"),
    type = "arxiv"
)
scholid::scholid_key(
    x    = c("10.1000/abc", "https://doi.org/10.1000/ABC"),
    type = "doi"
)

## ----format URLs--------------------------------------------------------------
x <- c(
  "doi:10.7717/peerj.4375",
  "https://doi.org/10.1000/182",
  "not a doi"
)
urls <- scholid::format_scholid(
    x    = x,
    type = "doi"
)
urls

## ----format round trip--------------------------------------------------------
scholid::normalize_scholid(
    x    = urls,
    type = "doi"
)

## ----format CURIEs------------------------------------------------------------
scholid::format_scholid(
    x    = c("PMID: 12345678", "https://pubmed.ncbi.nlm.nih.gov/7654321/"),
    type = "pmid",
    as   = "curie"
)

## ----format arXiv DOI---------------------------------------------------------
scholid::format_scholid(
    x    = c("arXiv:1706.03762v7", "hep-th/9901001"),
    type = "arxiv",
    as   = "doi"
)

## ----format missing form, error = TRUE----------------------------------------
try({
scholid::format_scholid(
    x    = "978-0-306-40615-7",
    type = "isbn",
    as   = "url"
)
})

## ----extract DOI--------------------------------------------------------------
txt <- c(
  "See https://doi.org/10.1000/182 and doi:10.5555/12345678.",
  "No identifier here.",
  NA
)
scholid::extract_scholid(
    text = txt,
    type = "doi"
)

## ----locate identifiers-------------------------------------------------------
txt <- c(
  "See doi:10.1000/182 and ORCID 0000-0002-1825-0097.",
  NA,
  "ISBN 978 0 306 40615 7 (PMID 12345678)"
)
hits <- scholid::locate_scholid(text = txt)
hits
substr(txt[hits$element], hits$start, hits$end)

## ----locate PMIDs only--------------------------------------------------------
scholid::locate_scholid(
    text  = txt[3],
    types = "pmid"
)

## ----classify id--------------------------------------------------------------
x <- c(
  "10.1000/182",
  "0000-0002-1825-0097",
  "PMC12345",
  "2101.00001v2",
  "not an id",
  NA
)
scholid::classify_scholid(x = x)

## ----normalization + classification-------------------------------------------
txt <- "Read https://doi.org/10.1000/182 (and ORCID 0000-0002-1825-0097)."
dois <- scholid::extract_scholid(txt, "doi")[[1]]
orcids <- scholid::extract_scholid(txt, "orcid")[[1]]

dois_n <- scholid::normalize_scholid(dois, "doi")
orcids_n <- scholid::normalize_scholid(orcids, "orcid")

scholid::classify_scholid(c(dois_n, orcids_n))
scholid::is_scholid(dois_n, "doi")
scholid::is_scholid(orcids_n, "orcid")

## ----classification does not work---------------------------------------------
x <- c(
  "https://doi.org/10.1000/182",
  "ORCID: 0000-0002-1825-0097",
  "arXiv:2101.00001",
  "PMID: 12345",
  "not an id"
)
scholid::classify_scholid(x)

## ----detect scholid type------------------------------------------------------
scholid::detect_scholid_type(x)

## ----detect scholid type with whitespaces-------------------------------------
scholid::detect_scholid_type(
  c(
    " 0000-0002-1825-0097 ",
    " 10.1000/182 ",
    "ISSN 0317-8471"
  )
)

