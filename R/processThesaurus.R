# Copyright 2025 Cancer Research Technology Limited.
#
# Licensed under a software academic use license provided with this software package (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at https://github.com/digital-cancer-research/nciTools
# For commercial use, please contact Cancer Research Horizons at crh-cpmarketing@cancer.org.uk
# Unless required by applicable law or agreed to in writing, software distributed under the License is distributed on an "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and limitations under the License.
#' Process the NCI Thesaurus
#'
#' @description
#' Processes raw NCI Thesaurus (NCIt) data into structured tables
#' suitable for terminology lookup, dictionary creation, and
#' hierarchical analysis.
#'
#' The function removes obsolete concepts, extracts preferred terms,
#' normalises parent relationships and synonyms, and applies
#' additional modifications to support downstream terminology matching.
#'
#' @param NCIt A data frame containing raw NCI Thesaurus data,
#'   typically returned by [downloadThesaurus()].
#'
#' @return
#' A named list containing three data frames:
#'
#' \describe{
#'   \item{thesaurus}{
#'     Processed NCIt concepts with the following columns:
#'     \itemize{
#'       \item `code`: NCIt concept code.
#'       \item `PT`: Preferred term.
#'       \item `parents`: List-column containing parent concept codes.
#'       \item `synonyms`: List-column containing concept synonyms.
#'       \item `semantic_type`: List-column containing semantic types.
#'     }
#'   }
#'   \item{parents}{
#'     A data frame containing `code` and `parents` columns,
#'     with one row per parent-child relationship.
#'   }
#'   \item{synonyms}{
#'     A data frame containing `code` and `synonyms` columns,
#'     with one row per concept-synonym relationship.
#'   }
#' }
#'
#' @details
#' The processing includes:
#'
#' \enumerate{
#'   \item Removing obsolete and retired concepts.
#'   \item Extracting the preferred term (`PT`) from the first
#'     synonym of each concept.
#'   \item Splitting pipe-delimited parent codes, synonyms, and
#'     semantic types into list-columns.
#'   \item Adding selected parent-child relationships, including
#'     relationships involving Solid Neoplasm (C9292),
#'     Adult Solid Neoplasm (C8101), and activating RAS Q61X
#'     (C177785).
#'   \item Adding selected synonyms to improve terminology matching.
#'   \item Removing predefined generic concepts and ambiguous synonyms
#'     that could produce incorrect dictionary matches.
#'   \item Removing synonyms containing parentheses.
#'   \item Applying additional concept-specific synonym exclusions.
#'   \item Creating separate tables of parent-child relationships
#'     and synonyms.
#' }
#'
#' These modifications are intended to support terminology matching
#' in downstream applications. Consequently, the processed data
#' do not represent an unmodified version of the NCI Thesaurus.
#'
#' @examples
#' \dontrun{
#' NCIt_raw <- downloadThesaurus()
#' thesaurus <- processThesaurus(NCIt = NCIt_raw)
#'
#' head(thesaurus$thesaurus)
#' head(thesaurus$parents)
#' head(thesaurus$synonyms)
#' }
#'
#' @seealso [downloadThesaurus()]
#'
#' @export
processThesaurus = function(NCIt) {


  # names(NCIt) <- c("code", "concept_IRI", "parents", "synonyms", "definition", "display_name", "concept_status", "semantic_type", "concept_in_subset")

  names(NCIt)[1:8] <- c("code", "concept_IRI", "parents", "synonyms", "definition", "display_name", "concept_status", "semantic_type")

  ## as per https://evs.nci.nih.gov/ftp1/NCI_Thesaurus/ReadMe.txt
  ## The first entry in the "synonyms" field is the preferred name of the concept.

  NCIt <- NCIt |>
    dplyr::filter(!grepl(pattern = 'Obsolete_Concept|Retired_Concept', x=NCIt$concept_status) ) |>
    dplyr::mutate(PT = gsub("\\|.*", "", synonyms)) |>  ##  use the first synonym as PT
    dplyr::select(code, PT, parents, synonyms, semantic_type) |>
    unique() |>
    dplyr::mutate(parents = strsplit(parents, split = '\\|')) |>
    dplyr::mutate(synonyms = strsplit(synonyms, split = '\\|')) |>
    dplyr::mutate(semantic_type = strsplit(semantic_type, split = '\\|'))

  ## parents, synonyms and semantic_type are now list-columns - need to unnest or use e.g. purrr::map for filtering etc

  ## specify solid neoplasms as a parent of all children of C3263 Neoplasm By Site, except C35813 Hematopoietic and Lymphatic System Neoplasm....
  ## also, all children of C4741 Neoplasm by Morphology except C27134 Hematopoietic and Lymphoid Cell Neoplasm
  solid_neoplasm_children <- NCIt |>
    dplyr::filter(purrr::map_lgl(parents, ~ any(c('C3263', 'C4741') %in% .))) |>
    merge(by.x = 'code', y = unique(dplyr::select(NCIt, code, PT)), by.y = 'code') |>
    dplyr::filter(!(code %in% c('C35813', 'C27134'))) |>
    dplyr::select(code, PT.x, parents) |>
    unique()

  solid_neoplasm_children

  for(i in 1:nrow(solid_neoplasm_children)) {
    child_code = solid_neoplasm_children$code[i]

    original_parents = NCIt |>
      dplyr::filter(code == child_code) |>
      dplyr::pull(parents) |>
      unlist()

    ## append C9292 (Solid Neoplasm) to original parents
    updated_parents = c(original_parents, 'C9292', 'C8101') |>       ## include C9292 Solid Neoplasm and C8101 Adult Solid Neoplasm
      unique() |>
      list()

    NCIt$parents[NCIt$code == child_code] = updated_parents

  }


  ## add  'RAS Q61X' as a synonym of C177785 Activating RAS Q61X
  NCIt <- NCIt |>
    dplyr::mutate(
      synonyms = purrr::map_if(synonyms, code == "C177785", ~ c(.x, "RAS Q61X"))
    )

  # Add parent-child relationships from C177785 to:
  # C203325 HRAS NP_005334.1:p.Q61X
  NCIt <- NCIt |>
    dplyr::mutate(
      parents = purrr::map_if(parents, code == "C203325", ~ c(.x, "C177785"))
    )
  # C107478 KRAS NP_004976.2:p.Q61X
  NCIt <- NCIt |>
    dplyr::mutate(
      parents = purrr::map_if(parents, code == "C107478", ~ c(.x, "C177785"))
    )
  # C107485 NRAS NP_002515.1:p.Q61X
  NCIt <- NCIt |>
    dplyr::mutate(
      parents = purrr::map_if(parents, code == "C107485", ~ c(.x, "C177785"))
    )



  generic_entities <- c('C36541', 'C178120', 'C97927', 'C9484', 'C93102', 'C3420', 'C19296', 'C45576', 'C45581', 'C45584', 'C171188', 'C20195', 'C19798', "C17354", "C45596", 'C177682', 'C165233', 'C189957', 'C18093', 'C189956', 'C36280', 'C177693', 'C177694', 'C18060', 'C36391', 'C18016', 'C19295')

  generic_synonyms <- c("Positive", "POSITIVE", "Yes", "Negative", "NEGATIVE", "Normal", 'Amplified', 'Exon 9', 'Exon 11', 'Exon 14', 'Exon 18', 'Exon 20 Insertion', 'Insertion', 'Mutation', 'Gene Mutation', 'Deletion', 'Gene Deletion', 'gene deletion', 'Amplification', 'Gene Amplification', 'Rearrangement', 'Gene Rearrangement', 'Fusion', 'Expression', 'Overexpression', 'Underexpression', 'Loss', 'LOH', 'Duplication', 'Internal Duplication', 'Frameshift', 'Splice Site')

  NCIt_pruned <- NCIt |>
    dplyr::filter(!code %in% generic_entities) |>        ## delete generic entities entirely
    dplyr::mutate(synonyms = purrr::map(synonyms, ~ setdiff(.x, generic_synonyms))) |>        ## drop generic synonyms for each entity (but keep non generic synonyms for each entity)
    # dplyr::mutate(synonyms = purrr::map(synonyms, ~ gsub("\\(|\\)", "", .x))) |>   ## delete any parentheses within synonyms values, as they cause issues with dictionary lookup
    dplyr::mutate(synonyms = purrr::map(synonyms, ~ .x[!stringr::str_detect(.x, "\\(|\\)")])) |>    ## omit any rows where synonyms value contains parentheses, as these cause issues with later use as dictionary
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C118396", true = purrr::map(synonyms, ~ .x[.x != "TP53"]), false = synonyms)
    ) |> ## delete 'TP53' as a synonym of TP53 gene mutation
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C71428", true = purrr::map(synonyms, ~ .x[!(.x %in% c('triple-negative breast cancer', 'TNBC'))]), false = synonyms)
    ) |>     ## delete this as a synonym of TNBC finding (to avoid clash with TNBC as cancer type)
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C118809", true = purrr::map(synonyms, ~ .x[.x != "Breast Cancer"]), false = synonyms)
    ) |> ## delete 'Breast Cancer' as a synonym of Childhood Breast Carcinoma
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C96271", true = purrr::map(synonyms, ~ .x[.x != "PIK3CA"]), false = synonyms)
    ) |> ## delete 'PIK3CA' as a synonym of PIK3CA Gene Mutation
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C104668", true = purrr::map(synonyms, ~ .x[.x != "Exon 11"]), false = synonyms)
    ) |> ## delete 'Exon 11' as a synonym of KIT Exon 11 Mutation
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C116397", true = purrr::map(synonyms, ~ .x[.x != "Exon 12"]), false = synonyms)
    ) |> ## delete 'Exon 12' as a synonym of PDGFRA Exon 12 Mutation
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C116399", true = purrr::map(synonyms, ~ .x[.x != "Exon 18"]), false = synonyms)
    ) |> ## delete 'Exon 18' as a synonym of PDGFRA Exon 18 Mutation
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C122768", true = purrr::map(synonyms, ~ .x[.x != "Exon 14"]), false = synonyms)
    ) |> ## delete 'Exon 14' as a synonym of KIT Exon 14 Mutation
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C19635", true = purrr::map(synonyms, ~ .x[.x != "BRCA1"]), false = synonyms)
    ) |> ## delete 'BRCA1' as a synonym of BRCA1 Gene Mutation
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C2194", true = purrr::map(synonyms, ~ .x[tolower(.x) != "sorafenib"]), false = synonyms)
    ) |> ## delete 'sorefenib' as a synonym of Sorafenib tosylate
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C9107", true = purrr::map(synonyms, ~ .x[.x != "Solid Tumor"]), false = synonyms)
    ) |> ## delete 'Solid tumor' as a synonym of Childhood Solid Neoplasm
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C8101", true = purrr::map(synonyms, ~ .x[.x != "Solid Tumor"]), false = synonyms)
    ) |> ## delete 'Solid tumor' as a synonym of Adult Solid Neoplasm
    dplyr::mutate(
      synonyms = dplyr::if_else(condition = code == "C40459", true = purrr::map(synonyms, ~ .x[.x != "ATM"]), false = synonyms)
    ) |> ## delete 'ATM' as a synonym of ATM Gene Mutation
    unique()



  # return(NCIt_pruned)
  ## create a table of parent-child relationships
  NCIt_parents = NCIt_pruned |>
    dplyr::select(code, parents) |>
    tidyr::unnest(cols = 'parents') |>
    as.data.frame() |>
    unique()

  ## create a table of synonyms
  NCIt_synonyms = NCIt_pruned |>
    dplyr::select(code, synonyms) |>
    tidyr::unnest(cols = 'synonyms') |>
    as.data.frame() |>
    unique()


  return(list(
    thesaurus = NCIt_pruned,
    parents = NCIt_parents,
    synonyms = NCIt_synonyms
  ))
}
