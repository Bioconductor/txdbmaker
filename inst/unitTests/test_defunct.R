test_BioMart_functions_are_defunct <- function()
{
    checkException(makeTxDbFromBiomart(), silent=TRUE)
    checkException(getChromInfoFromBiomart(), silent=TRUE)
    checkException(makeTxDbPackageFromBiomart(), silent=TRUE)
}
