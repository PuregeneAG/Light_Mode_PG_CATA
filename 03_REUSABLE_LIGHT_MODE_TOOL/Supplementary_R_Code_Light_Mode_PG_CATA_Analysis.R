############################################################
## 0. Install + load required libraries
############################################################
required_packages <- c(
        "rstudioapi",
        "readxl",
        "dplyr",
        "tidyr",
        "stringr",
        "ggplot2",
        "forcats",
        "ggtext",
        "writexl"
)

installed <- rownames(installed.packages())

cat("Checking required packages...\n")

for (pkg in required_packages) {
        if (!pkg %in% installed) {
                install.packages(pkg, repos = "https://cloud.r-project.org")
        }
        library(pkg, character.only = TRUE)
}

############################################################
## 1. Portable file paths
############################################################
get_script_dir <- function() {
        args <- commandArgs(trailingOnly = FALSE)
        file_arg <- grep("^--file=", args, value = TRUE)
        if (length(file_arg) > 0) return(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
        if (rstudioapi::isAvailable()) return(dirname(normalizePath(rstudioapi::getSourceEditorContext()$path)))
        normalizePath(getwd())
}

script_dir <- get_script_dir()
input_dir <- script_dir
data_file <- file.path(input_dir, "Raw_Sensory_Data.xlsx")
map_file <- file.path(input_dir, "LM_Code_to_GID_Mapping.xlsx")

output_dir <- file.path(input_dir, "OUTPUTS")
if (dir.exists(output_dir) && length(list.files(output_dir, recursive = TRUE))) {
        warning("OUTPUTS contains earlier files. Same-named files will be replaced; other files remain. Use a fresh session folder when changing samples.")
}
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

percent_plot_dir <- file.path(output_dir, "LM_Percent_Profile_Plots")
dir.create(percent_plot_dir, showWarnings = FALSE, recursive = TRUE)

############################################################
## 1A. Input checks
############################################################
required_files <- c(data_file, map_file)
missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0) {
        stop(
                paste0(
                        "Missing required file(s):\n",
                        paste(" -", basename(missing_files), collapse = "\n"),
                        "\n\nPlace these files in the same folder as the R script:\n",
                        " - Raw_Sensory_Data.xlsx\n",
                        " - LM_Code_to_GID_Mapping.xlsx"
                )
        )
}

############################################################
## Helpers
############################################################
shorten_list <- function(x, max_items = 3) {
        if (is.na(x) || str_trim(x) == "") return("")
        parts <- str_split(x, ",\\s*")[[1]]
        if (length(parts) <= max_items) paste(parts, collapse = ", ")
        else paste0(paste(parts[1:max_items], collapse = ", "), ", ...")
}

############################################################
## 2. Read LM <-> GID mapping
############################################################
lm_map_raw <- read_excel(map_file)

if (!("LM_Code" %in% names(lm_map_raw))) {
        stop("Mapping file must contain a column named 'LM_Code'.")
}

if (!("GID" %in% names(lm_map_raw))) {
        stop("Mapping file must contain a column named 'GID'.")
}

lm_map <- lm_map_raw %>%
        transmute(
                LMCode = sub("^LM_", "", trimws(as.character(LM_Code))),
                GID = trimws(as.character(GID)),
                Harvest_Batch = if ("Harvest_Batch" %in% names(lm_map_raw))
                        as.character(lm_map_raw$Harvest_Batch) else NA_character_
        ) %>%
        filter(!(is.na(LMCode) & is.na(GID))) %>%
        mutate(LM = paste0("LM_", LMCode))
if (anyNA(lm_map$LMCode) || any(!grepl("^[0-9]+$", lm_map$LMCode)) ||
    anyDuplicated(lm_map$LMCode) || anyNA(lm_map$GID) || any(!nzchar(lm_map$GID))) {
        stop("Mapping needs one unique numeric LM code and a nonblank GID per sample.")
}

all_categories <- c(
        "Cheesy/Sweaty", "Citrus/Terpentine", "Earthy/Musty/Moldy",
        "Floral", "Fruity", "Herbal/Spicy", "Resinous/Pine-like",
        "Skunky/Animalic", "Tropical/Exotic"
)

############################################################
## 3. Read CATA dataset and reshape
############################################################
raw <- read_excel(data_file, col_types = "text")
if (!nrow(raw)) stop("The response worksheet is empty. Add one row per panelist.")

# Prefer the stable anonymized identifier. Do not use the empty Forms Name field.
if ("Participant_ID" %in% names(raw)) {
        ids <- trimws(as.character(raw$Participant_ID))
} else if ("Your name" %in% names(raw)) {
        ids <- trimws(as.character(raw[["Your name"]]))
} else {
        stop("Provide Participant_ID (preferred) or Your name in the response sheet.")
}
if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(tolower(ids))) {
        stop("Participant identifiers must be populated and unique within a session.")
}
raw[["Your name"]] <- ids
raw$Participant_ID <- ids

lm_cols <- names(raw)[grepl("LM_", names(raw))]
ignored_cols <- setdiff(names(raw), c(lm_cols, "Participant_ID", "Your name"))
suspect_cols <- ignored_cols[grepl("^\\s*lm[ _]?[0-9]|select all parental|ammonia|optional", ignored_cols, ignore.case = TRUE)]
if (length(suspect_cols)) stop("Question headings need an LM_ code: ", paste(suspect_cols, collapse = "; "))
if (length(ignored_cols)) message("Ignoring non-question columns: ", paste(ignored_cols, collapse = "; "))

if (length(lm_cols) == 0) {
        stop("No columns containing 'LM_' were detected in the input data file.")
}

question_types <- ifelse(grepl("optional", lm_cols, ignore.case = TRUE), "Optional",
                         ifelse(grepl("Ammonia", lm_cols, ignore.case = TRUE), "Ammonia",
                                ifelse(grepl("Select all parental", lm_cols, fixed = TRUE), "Parental", "Unknown")))
if (any(question_types == "Unknown")) {
        stop("Unrecognized question headings. Use the supplied Excel template: ",
             paste(lm_cols[question_types == "Unknown"], collapse = "; "))
}
question_lms <- str_extract(lm_cols, "LM_[0-9]+")
if (anyNA(question_lms)) stop("Each question heading must contain LM_ followed by digits.")
if (anyDuplicated(paste(question_lms, question_types))) {
        stop("Use only one question of each type per sample.")
}
sample_lms <- question_lms[question_types == "Parental"]
if (!length(sample_lms) || !setequal(sample_lms, question_lms[question_types == "Ammonia"]) ||
    any(!question_lms %in% sample_lms)) {
        stop("Each sample needs one category question and one Ammonia question. Optional comments may be omitted.")
}
if (any(!sample_lms %in% lm_map$LM)) {
        stop("Missing mapping for: ", paste(setdiff(sample_lms, lm_map$LM), collapse = ", "))
}

clean <- raw %>%
        rename(PanelistName = `Your name`) %>%
        mutate(PanelistID = Participant_ID) %>%
        select(PanelistID, PanelistName, all_of(lm_cols)) %>%
        pivot_longer(
                cols      = -c(PanelistID, PanelistName),
                names_to  = "Question",
                values_to = "Response"
        ) %>%
        mutate(
                LM   = str_extract(Question, "LM_\\d+"),
                Type = question_types[match(Question, lm_cols)]
        )

############################################################
## 4. Expand parental selections
############################################################
parental <- clean %>%
        filter(Type == "Parental", !is.na(Response)) %>%
        # Microsoft Forms commonly separates multiple selections with semicolons,
        # whereas Google Forms and other tools may use commas. Accept both.
        mutate(Category = str_split(Response, "[;,]")) %>%
        unnest(Category) %>%
        mutate(Category = str_trim(Category)) %>%
        filter(Category != "") %>%
        # CATA is binary for each participant-sample-category combination.
        # Duplicate category text in one exported cell counts as one selection.
        distinct(PanelistID, LM, Category, .keep_all = TRUE)

unknown <- setdiff(unique(parental$Category), all_categories)
if (length(unknown)) stop("Unrecognized categories: ", paste(unknown, collapse = "; "),
                         ". Use the nine labels listed in the guide; outputs were not calculated.")
if (any(!sample_lms %in% parental$LM)) {
        stop("No category selections for: ", paste(setdiff(sample_lms, parental$LM), collapse = ", "),
             ". Check whether the samples were assessed before calculating percentages.")
}
blank_aroma <- clean %>% filter(Type == "Parental", is.na(Response) | trimws(Response) == "")
if (nrow(blank_aroma)) warning(nrow(blank_aroma),
        " blank aroma response(s) excluded from sample denominators. Confirm whether these were skipped evaluations; blank does not establish absence of aroma.")

cat("\nDetected aroma categories in raw panelist responses:\n")
print(sort(unique(parental$Category)))

panel_size <- parental %>%
        group_by(LM) %>%
        summarise(PanelSize = n_distinct(PanelistID), .groups = "drop")

freq <- parental %>%
        count(LM, Category, name = "Votes")

############################################################
## 5. Dominant / Secondary + tie logic
############################################################
consensus <- freq %>%
        group_by(LM) %>%
        summarise(
                DomVotes = max(Votes),
                DominantSet = paste(Category[Votes == DomVotes], collapse = ", "),
                Nmax = sum(Votes == DomVotes),
                
                SecVotes = ifelse(
                        any(Votes < DomVotes & Votes >= 2),
                        max(Votes[Votes < DomVotes & Votes >= 2]),
                        NA_integer_
                ),
                Nsec = ifelse(!is.na(SecVotes), sum(Votes == SecVotes & Votes < DomVotes), 0L),
                SecondarySet = ifelse(is.na(SecVotes), "", paste(Category[Votes == SecVotes], collapse = ", ")),
                .groups = "drop"
        ) %>%
        mutate(
                HasTieTop = Nmax >= 2,
                DominantCall = ifelse(DomVotes < 3 | HasTieTop, "None", DominantSet)
        )

############################################################
## 6. Ammonia QC
############################################################
ammonia_responses <- clean %>%
        filter(Type == "Ammonia") %>%
        mutate(Response = str_to_lower(str_trim(Response)))
invalid_ammonia <- setdiff(na.omit(ammonia_responses$Response), c("yes", "no", ""))
if (length(invalid_ammonia)) stop("Ammonia responses must be Yes, No or blank.")
ammonia <- ammonia_responses %>%
        mutate(IsYes = Response == "yes", Answered = !is.na(Response) & Response != "") %>%
        group_by(LM) %>%
        summarise(AmmoniaYes = sum(IsYes, na.rm = TRUE),
                  Complete = all(Answered), .groups = "drop") %>%
        mutate(AmmoniaFlag = case_when(
                AmmoniaYes >= 3 ~ "FAIL",
                !Complete ~ "INCOMPLETE",
                AmmoniaYes == 2 ~ "WARN",
                TRUE ~ "PASS"
        )) %>% select(-Complete)

############################################################
## 7. Merge everything
############################################################
summary_table <- consensus %>%
        left_join(panel_size, by = "LM") %>%
        left_join(ammonia,    by = "LM") %>%
        left_join(lm_map,     by = "LM")

############################################################
## 8. Build summary Excel output
############################################################
max_summary <- summary_table %>%
        rowwise() %>%
        mutate(
                SecondaryLabel = {
                        if (isTRUE(HasTieTop)) {
                                "N/A (not assessed due to dominant tie)"
                        } else if (!is.na(SecVotes) && SecondarySet != "" && Nsec > 1) {
                                paste0(
                                        "N/A (tie between: ",
                                        shorten_list(SecondarySet, 3),
                                        " — ",
                                        SecVotes, "/", PanelSize,
                                        " each)"
                                )
                        } else if (!is.na(SecVotes) && SecondarySet != "" && Nsec == 1) {
                                paste0(
                                        shorten_list(SecondarySet, 3),
                                        " (", SecVotes, "/", PanelSize, ")"
                                )
                        } else {
                                ""
                        }
                },
                
                ConsensusAroma = if (DomVotes < 3) {
                        "Not reached"
                } else if (isTRUE(HasTieTop)) {
                        "Mixed / No dominant"
                } else if (!is.na(SecVotes) && SecondarySet != "") {
                        if (Nsec > 1) paste0(DominantSet, " dominant; mixed secondary profile")
                        else paste0(DominantSet, " dominant with ", shorten_list(SecondarySet, 3), " secondary notes")
                } else {
                        paste0(DominantSet, " dominant")
                },
                
                DominantTieCategories = if (isTRUE(HasTieTop)) DominantSet else ""
        ) %>%
        ungroup() %>%
        select(
                LM, LMCode, GID, Harvest_Batch,
                `Dominant call`        = DominantCall,
                `Dominant tie set`     = DominantTieCategories,
                `Secondary call`       = SecondaryLabel,
                `Consensus aroma call` = ConsensusAroma,
                `Ammonia call`         = AmmoniaFlag,
                AmmoniaYes,
                PanelSize
        ) %>%
        arrange(LM)

write_xlsx(
        max_summary,
        path = file.path(output_dir, "Max_Aroma_Summary.xlsx")
)

############################################################
## 9. Aroma categories in fixed order: 9-category version
############################################################
# The nine-category vocabulary is checked before aggregation.

############################################################
## 10. Export category vote percentages per sample
############################################################
category_percent_long <- expand_grid(
        LM = unique(summary_table$LM),
        Category = all_categories
) %>%
        left_join(freq, by = c("LM", "Category")) %>%
        left_join(panel_size, by = "LM") %>%
        left_join(lm_map, by = "LM") %>%
        mutate(
                Votes   = replace_na(Votes, 0L),
                Percent = ifelse(!is.na(PanelSize) & PanelSize > 0,
                                 round(100 * Votes / PanelSize, 1),
                                 NA_real_)
        ) %>%
        select(LM, LMCode, GID, Category, Votes, PanelSize, Percent) %>%
        arrange(LM, factor(Category, levels = all_categories))

category_percent_wide <- category_percent_long %>%
        select(LM, LMCode, GID, Category, Percent) %>%
        pivot_wider(
                names_from  = Category,
                values_from = Percent
        ) %>%
        arrange(LM)

write_xlsx(
        list(
                Category_Percent_Long = category_percent_long,
                Category_Percent_Wide = category_percent_wide
        ),
        path = file.path(output_dir, "Aroma_Category_Percentages.xlsx")
)

############################################################
## 11. Export panelist-level raw votes
############################################################
panel_votes <- parental %>%
        select(PanelistID, PanelistName, LM, Category) %>%
        arrange(LM, PanelistID, Category)

ammo_votes <- clean %>%
        filter(Type == "Ammonia") %>%
        mutate(IsYes = case_when(is.na(Response) | str_trim(Response) == "" ~ NA_integer_, str_to_lower(str_trim(Response)) == "yes" ~ 1L, TRUE ~ 0L)) %>%
        select(PanelistID, PanelistName, LM, IsYes) %>%
        arrange(LM, PanelistID)

write_xlsx(
        list(
                CATA_votes    = panel_votes,
                Ammonia_votes = ammo_votes
        ),
        path = file.path(output_dir, "Panelist_Raw_Votes.xlsx")
)

############################################################
## 12. Plot function: LM-level vote barplots
############################################################
plot_lm <- function(lm_id) {
        
        lm_data <- freq %>% filter(LM == lm_id)
        
        lm_data_full <- tibble(Category = all_categories) %>%
                left_join(lm_data, by = "Category") %>%
                mutate(Votes = replace_na(Votes, 0L))
        
        lm_info <- summary_table %>% filter(LM == lm_id)
        
        dominant_set <- lm_info$DominantSet
        dvotes       <- lm_info$DomVotes
        secvotes     <- lm_info$SecVotes
        nsec         <- lm_info$Nsec
        panel_n      <- lm_info$PanelSize
        ammo_flag    <- lm_info$AmmoniaFlag
        ammo_yes     <- lm_info$AmmoniaYes
        gid          <- lm_info$GID
        lmcode       <- lm_info$LMCode
        has_tie_top  <- lm_info$HasTieTop
        harvest      <- ifelse(!is.na(lm_info$Harvest_Batch) & lm_info$Harvest_Batch != "N/A",
                               paste0(" \u2013 ", lm_info$Harvest_Batch), "")
        
        secondary_short <- {
                if (isTRUE(has_tie_top)) {
                        ""
                } else if (is.na(lm_info$SecondarySet) || lm_info$SecondarySet == "") {
                        ""
                } else {
                        shorten_list(lm_info$SecondarySet, 3)
                }
        }
        
        if (dvotes < 3) {
                subtitle1  <- "<b>Dominant call:</b> None – Threshold not reached"
                subtitle2  <- "<b>Secondary call:</b> None"
                aroma_call <- "Not reached"
                
        } else if (isTRUE(has_tie_top)) {
                subtitle1 <- paste0(
                        "<b>Dominant call:</b> None – Mixed / No clear dominant (tie; ",
                        dvotes, " votes each)"
                )
                subtitle2 <- "<b>Secondary call:</b> N/A (not assessed due to dominant tie)"
                aroma_call <- "Mixed / No dominant"
                
        } else {
                subtitle1 <- paste0("<b>Dominant call:</b> ", dominant_set, " (", dvotes, "/", panel_n, ")")
                
                if (!is.na(secvotes) && secondary_short != "") {
                        if (nsec > 1) {
                                subtitle2 <- paste0(
                                        "<b>Secondary call:</b> N/A (tie between: ",
                                        secondary_short,
                                        " – ", secvotes, "/", panel_n, " each)"
                                )
                                aroma_call <- paste0(dominant_set, " dominant; mixed secondary profile")
                        } else {
                                subtitle2 <- paste0("<b>Secondary call:</b> ", secondary_short, " (", secvotes, "/", panel_n, ")")
                                aroma_call <- paste0(dominant_set, " dominant with ", secondary_short, " secondary notes")
                        }
                } else {
                        subtitle2  <- "<b>Secondary call:</b> None"
                        aroma_call <- paste0(dominant_set, " dominant")
                }
        }
        
        subtitle3 <- paste0("<b>Consensus Aroma call:</b> ", aroma_call)
        ammo_n <- clean %>%
                filter(LM == lm_id, Type == "Ammonia") %>%
                summarise(n = sum(!is.na(Response) & str_trim(Response) != "")) %>% pull(n)
        subtitle4 <- paste0("<b>Ammonia call:</b> ", ammo_flag, " (", ammo_yes, "/", ammo_n, ")")
        subtitle_block <- paste(subtitle1, subtitle2, subtitle3, subtitle4, sep = "<br>")
        
        ggplot(
                lm_data_full,
                aes(
                        x = fct_relevel(Category, all_categories),
                        y = Votes,
                        fill = Category
                )
        ) +
                geom_col() +
                geom_text(aes(label = Votes), vjust = -0.3, size = 4) +
                scale_fill_hue() +
                scale_y_continuous(breaks = 0:panel_n, limits = c(0, panel_n)) +
                theme_minimal(base_size = 16) +
                theme(
                        plot.background  = element_rect(fill = "white", color = NA),
                        panel.background = element_rect(fill = "white", color = NA),
                        panel.grid.minor = element_blank(),
                        axis.text.x      = element_text(angle = 45, hjust = 1, size = 15),
                        legend.position  = "none",
                        plot.title       = element_text(face = "bold", size = 19),
                        plot.subtitle    = ggtext::element_markdown(size = 15, lineheight = 1.35)
                ) +
                labs(
                        title    = paste0(lm_id, " (LMCode: ", lmcode, ") – GID: ", gid, harvest),
                        subtitle = subtitle_block,
                        x        = "Parental Aroma Categories",
                        y        = "Number of Panelists"
                )
}

############################################################
## 13. Export LM-level vote plots
############################################################
unique_lms <- unique(freq$LM)

for (lm in unique_lms) {
        ggsave(
                filename = file.path(output_dir, paste0(lm, "_PG_CATA_plot.png")),
                plot     = plot_lm(lm),
                width    = 11,
                height   = 7,
                dpi      = 300,
                bg       = "white"
        )
}

############################################################
## 14. Breeder-friendly percent profile plot per LM
############################################################
plot_lm_percent_profile <- function(lm_id) {
        
        lm_percent_data <- category_percent_long %>%
                filter(LM == lm_id) %>%
                mutate(
                        Category = factor(Category, levels = all_categories)
                ) %>%
                arrange(desc(Percent), Category) %>%
                mutate(
                        Category = factor(Category, levels = rev(unique(as.character(Category))))
                )
        
        lm_info <- lm_percent_data %>%
                distinct(LM, LMCode, GID, PanelSize) %>%
                left_join(lm_map %>% select(LM, Harvest_Batch), by = "LM")
        
        top3 <- lm_percent_data %>%
                arrange(desc(Percent), Category) %>%
                slice_head(n = 3) %>%
                mutate(Label = paste0(Category, " ", Percent, "%")) %>%
                pull(Label) %>%
                paste(collapse = " | ")
        
        ggplot(
                lm_percent_data,
                aes(x = Category, y = Percent, fill = Category)
        ) +
                geom_col() +
                geom_text(aes(label = paste0(Percent, "%")), hjust = -0.15, size = 4) +
                coord_flip() +
                scale_fill_hue() +
                scale_y_continuous(
                        limits = c(0, 100),
                        breaks = seq(0, 100, 10),
                        expand = expansion(mult = c(0, 0.08))
                ) +
                theme_minimal(base_size = 16) +
                theme(
                        plot.background  = element_rect(fill = "white", color = NA),
                        panel.background = element_rect(fill = "white", color = NA),
                        panel.grid.minor = element_blank(),
                        axis.text.y      = element_text(size = 14),
                        axis.text.x      = element_text(size = 13),
                        legend.position  = "none",
                        plot.title       = element_text(face = "bold", size = 19),
                        plot.subtitle    = element_text(size = 14, lineheight = 1.2)
                ) +
                labs(
                        title = paste0(lm_id, " (LMCode: ", lm_info$LMCode[1], ") – GID: ", lm_info$GID[1],
                                       ifelse(!is.na(lm_info$Harvest_Batch[1]) & lm_info$Harvest_Batch[1] != "N/A",
                                              paste0(" \u2013 ", lm_info$Harvest_Batch[1]), "")),
                        subtitle = paste0(
                                "Panel agreement profile (n = ", lm_info$PanelSize[1], ")\n",
                                "Top profile: ", top3
                        ),
                        x = "Parental Aroma Categories",
                        y = "Panel Agreement (%)"
                )
}

############################################################
## 15. Export breeder-friendly percent profile plots
############################################################
for (lm in unique_lms) {
        ggsave(
                filename = file.path(percent_plot_dir, paste0(lm, "_Percent_Profile.png")),
                plot     = plot_lm_percent_profile(lm),
                width    = 10,
                height   = 7,
                dpi      = 300,
                bg       = "white"
        )
}

############################################################
## 16. Done
############################################################
message(
        "Done. Recomputed Max_Aroma_Summary.xlsx + Panelist_Raw_Votes.xlsx + ",
        "Aroma_Category_Percentages.xlsx + LM vote plots + breeder-friendly percent profile plots exported to: ",
        output_dir
)

# Actual verification environment, not a reconstruction of historical versions.
writeLines(capture.output(sessionInfo()), file.path(output_dir, "sessionInfo.txt"))
