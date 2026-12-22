# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/nciTools
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Download the Latest NCI Thesaurus
#'
#' @description
#' Downloads the latest NCI Thesaurus flat file, extracts its contents,
#' and loads the data into an R data frame.
#'
#' @details
#' The NCI Thesaurus (NCIt) is a reference terminology covering a broad
#' range of topics relevant to cancer and biomedical research.
#'
#' The flat file is downloaded from:
#' \url{https://evs.nci.nih.gov/ftp1/NCI_Thesaurus/Thesaurus.FLAT.zip}
#'
#' Downloaded files are extracted to a temporary directory and deleted
#' after the data have been loaded into memory.
#'
#' @return
#' A data frame containing the NCI Thesaurus concepts, with columns:
#' \describe{
#'   \item{code}{Unique NCIt concept code.}
#'   \item{concept_IRI}{Concept Internationalized Resource Identifier.}
#'   \item{parents}{Parent concept codes.}
#'   \item{synonyms}{Concept synonyms.}
#'   \item{definition}{Concept definition.}
#'   \item{display_name}{Preferred display name.}
#'   \item{concept_status}{Concept status.}
#'   \item{semantic_type}{Semantic type classification.}
#' }
#'
#' @examples
#' \dontrun{
#' NCIt_raw <- downloadThesaurus()
#' }
#'
#' @export
downloadThesaurus = function() {
  ## latest version should always be at this url...
  NCItURL <- "https://evs.nci.nih.gov/ftp1/NCI_Thesaurus/Thesaurus.FLAT.zip"

  # 1. Create a temporary file for the zip
  zip_file <- tempfile(fileext = ".zip")
  on.exit(unlink(zip_file), add = TRUE)
  # 2. Download the file
  tryCatch(
    {
      utils::download.file(
        NCItURL,
        destfile = zip_file,
        mode = "wb",
        quiet = TRUE
      )
    },
    error = function(e) {
      stop(
        "Failed to download NCI Thesaurus: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  # 3. Create a temporary directory for extraction
  unzip_dir <- tempfile()
  dir.create(unzip_dir)
  # 4. Unzip into the temp directory
  utils::unzip(zip_file, exdir = unzip_dir)


  unzipped_filepath = paste(unzip_dir, "Thesaurus.txt", sep = "/")

  # 5. Load data into memory
  NCIt_raw <- utils::read.table(unzipped_filepath, header = FALSE, sep = "\t", comment.char = "", fill = TRUE, stringsAsFactors = FALSE, quote = "")
  # 6. Clean up immediately (zip + extracted files)
  unlink(c(zip_file, unzip_dir), recursive = TRUE, force = TRUE)

  names(NCIt_raw)[1:8] <- c("code", "concept_IRI", "parents", "synonyms", "definition", "display_name", "concept_status", "semantic_type")

  return(NCIt_raw)

}
