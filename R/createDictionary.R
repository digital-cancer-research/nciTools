# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/nciTools
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Create a Dictionary from NCI Thesaurus Data
#'
#' @description
#' Creates a dictionary of NCI Thesaurus (NCIt) concepts belonging
#' to one or more specified semantic types.
#'
#' The dictionary maps NCIt concept codes to their associated
#' synonyms and is intended for terminology lookup and text
#' annotation tasks.
#'
#' @param source_data A data frame containing processed NCIt concepts,
#'   typically the `thesaurus` element returned by [processThesaurus()].
#'   Must contain the columns `code`, `synonyms`, and `semantic_type`,
#'   with `synonyms` and `semantic_type` stored as list-columns.
#'
#' @param semantic_types A character vector specifying one or more
#'   semantic types to include in the dictionary. Concepts are
#'   included if they belong to at least one specified semantic type.
#'
#' @return
#' A `quanteda` dictionary object containing NCIt concept codes
#' as dictionary keys and their associated synonyms as values.
#' Each key corresponds to a unique NCIt concept code, and each
#' value contains a character vector of synonyms for that concept.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Expands the `synonyms` and `semantic_type` list-columns.
#'   \item Filters concepts to retain only the specified semantic types.
#'   \item Removes duplicate records.
#'   \item Groups synonyms by NCIt concept code.
#'   \item Converts the resulting mapping into a
#'     `quanteda::dictionary` object.
#' }
#'
#' The dictionary includes the synonyms provided in `source_data`.
#' Any filtering or modification of synonyms should therefore be
#' performed before calling this function.
#'
#' @examples
#' \dontrun{
#' NCIt_raw <- downloadThesaurus()
#' thesaurus <- processThesaurus(NCIt = NCIt_raw)
#'
#' cancer_dict <- createDictionary(
#'   source_data = thesaurus$thesaurus,
#'   semantic_types = "Neoplastic Process"
#' )
#'
#' print(cancer_dict)
#' }
#'
#' @seealso [processThesaurus()]
#'
#' @export
createDictionary = function(source_data, semantic_types) {

  ## creat dictionary
  source_data |>
    tidyr::unnest(cols = 'synonyms') |>
    tidyr::unnest(cols = 'semantic_type') |>
    as.data.frame() |>
    dplyr::filter(semantic_type %in% semantic_types) |>
    dplyr::select(code, synonyms) |>
    dplyr::distinct() |>
    utils::unstack(form = synonyms ~ code) |>         ## convert to named list where keys = codes, values = synonyms
    as.list() |>                               ## unstack() output is coerced to dataframe, dictionary() needs named list as input
    quanteda::dictionary()

}
