\name{txdbmaker-defunct}

\alias{txdbmaker-defunct}
\alias{makeTxDbFromBiomart}
\alias{getChromInfoFromBiomart}
\alias{makeTxDbPackageFromBiomart}

\title{Defunct functions in package \pkg{txdbmaker}}

\description{
  The functions listed below are defunct and will be removed in a future
  version of \pkg{txdbmaker}.
}

\usage{
makeTxDbFromBiomart(...)
getChromInfoFromBiomart(...)
makeTxDbPackageFromBiomart(...)
}

\arguments{
  \item{...}{Ignored.}
}

\details{
  Ensembl BioMart is being retired (the legacy site is frozen at
  Ensembl 116), so \code{makeTxDbFromBiomart},
  \code{getChromInfoFromBiomart}, and \code{makeTxDbPackageFromBiomart}
  are defunct. Use one of the following instead:
  \itemize{
    \item \code{\link{makeTxDbFromGFF}} on a GTF file from the Ensembl
          FTP server (\url{https://ftp.ebi.ac.uk/pub/ensembl/}).
    \item \code{\link{makeTxDbFromEnsembl}}, which queries the Ensembl
          MySQL server directly.
    \item \code{\link{makeTxDbPackage}} to turn the resulting
          \link[GenomicFeatures]{TxDb} object into an annotation package.
  }
}

\seealso{
  \code{\link[base]{Defunct}}
}

\examples{
\dontrun{
## Instead of makeTxDbFromBiomart(dataset="hsapiens_gene_ensembl"):
gtf_url <- paste0("https://ftp.ebi.ac.uk/pub/ensembl/release-116/gtf/",
                  "homo_sapiens/Homo_sapiens.GRCh38.116.gtf.gz")
txdb <- makeTxDbFromGFF(gtf_url, organism="Homo sapiens")
}
}

\keyword{internal}
