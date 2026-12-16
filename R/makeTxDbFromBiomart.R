### =========================================================================
### Defunct BioMart functions
### -------------------------------------------------------------------------
###
### Ensembl BioMart is being retired (the legacy site is frozen at Ensembl
### 116), so makeTxDbFromBiomart(), getChromInfoFromBiomart(), and
### makeTxDbPackageFromBiomart() are now defunct.
### See ?`txdbmaker-defunct`.
###

.defunct_BioMart_function <- function(fun)
{
    .Defunct(msg=wmsg(
        "Ensembl BioMart is being retired so ", fun, "() is now ",
        "defunct. Please use makeTxDbFromGFF() on a GTF file from the ",
        "Ensembl FTP server (https://ftp.ebi.ac.uk/pub/ensembl/) or ",
        "makeTxDbFromEnsembl() instead. See ?`txdbmaker-defunct` for ",
        "more information."
    ))
}

makeTxDbFromBiomart <- function(...)
    .defunct_BioMart_function("makeTxDbFromBiomart")

getChromInfoFromBiomart <- function(...)
    .defunct_BioMart_function("getChromInfoFromBiomart")

makeTxDbPackageFromBiomart <- function(...)
    .defunct_BioMart_function("makeTxDbPackageFromBiomart")
