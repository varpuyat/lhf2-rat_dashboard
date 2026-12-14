# =============================================================================
# make_form_lgu_options.R — build the LGU dropdown lists for the RAT Google Form
# from the PSGC datafile. Run from the app folder:
#   source("tools/make_form_lgu_options.R")
# Writes:
#   data/form_lgu_options.csv      every dropdown option with its PSGC code
#                                  (the app uses this to match answers exactly)
#   tools/form_lgu_options.json    the same lists, for build_lgu_dropdowns.gs
# Re-run when a new PSGC release changes LGUs, then re-run the Apps Script on a
# fresh copy of the form.
# =============================================================================
source("R/rat_core.R", encoding = "UTF-8")

p <- load_psgc(file.path("data", "PSGC1Q2026PublicationDatafile.xlsx"))
prov <- p %>% filter(geo_level == "Prov") %>%
  transmute(section_key = substr(psgc10, 1, 5), section_name = psgc_name, psgc10)

# Readable labels: "City of Naga" -> "Naga City"
city_label <- function(x) ifelse(grepl("^City of ", x), paste(sub("^City of ", "", x), "City"), x)

lgus <- p %>% filter(geo_level %in% c("City", "Mun")) %>%
  mutate(prefix = substr(psgc10, 1, 5),
         label = ifelse(geo_level == "City", city_label(psgc_name), psgc_name),
         kind = case_when(city_class == "HUC" ~ "Highly urbanized city",
                          city_class == "ICC" ~ "Independent component city",
                          geo_level == "City" ~ "Component city",
                          TRUE ~ "Municipality"))

# HUCs outside Metro Manila sit outside any province in the PSGC, but
# respondents look for them under the province they are in.
huc_home <- c(
  "City of Baguio" = "Benguet", "City of Angeles" = "Pampanga", "City of Olongapo" = "Zambales",
  "City of Lucena" = "Quezon", "City of Puerto Princesa" = "Palawan", "City of Iloilo" = "Iloilo",
  "City of Bacolod" = "Negros Occidental", "City of Cebu" = "Cebu", "City of Lapu-Lapu" = "Cebu",
  "City of Mandaue" = "Cebu", "City of Tacloban" = "Leyte", "City of Zamboanga" = "Zamboanga del Sur",
  "City of Cagayan De Oro" = "Misamis Oriental", "City of Iligan" = "Lanao del Norte",
  "City of Davao" = "Davao del Sur", "City of General Santos" = "South Cotabato",
  "City of Butuan" = "Agusan del Norte", "City of Isabela" = "Basilan")
stopifnot(all(names(huc_home) %in% lgus$psgc_name), all(huc_home %in% prov$section_name))

inside <- lgus %>% filter(prefix %in% prov$section_key) %>%
  inner_join(prov %>% select(section_key, section_name), by = c("prefix" = "section_key")) %>%
  transmute(section_key = prefix, section_name, label, psgc10, kind)
homed <- lgus %>% filter(psgc_name %in% names(huc_home)) %>%
  mutate(section_name = unname(huc_home[psgc_name])) %>%
  left_join(prov %>% select(section_key, section_name), by = "section_name") %>%
  transmute(section_key, section_name, label, psgc10, kind)
outside <- lgus %>% filter(!prefix %in% prov$section_key) %>%
  mutate(label = ifelse(substr(psgc10, 1, 3) == "199", paste0(label, " (Special Geographic Area, BARMM)"),
                 ifelse(substr(psgc10, 1, 2) == "13", paste0(label, " (NCR)"), label))) %>%
  transmute(section_key = "OTHER", section_name = "HUC, NCR and other cities not under a province",
            label, psgc10, kind)

own <- prov %>% transmute(section_key, section_name, label = paste("Provincial Government of", section_name),
                          psgc10, kind = "Province")

opts <- bind_rows(inside, homed) %>%
  # A municipality named like its province gets a tag, so the label can never
  # be mistaken for the province itself (e.g. Romblon, Romblon).
  mutate(label = ifelse(toupper(label) == toupper(section_name), paste0(label, " (municipality)"), label)) %>%
  arrange(section_name, toupper(label)) %>%
  bind_rows(own, ., outside %>% arrange(toupper(label))) %>%
  group_by(section_key) %>%
  arrange(kind != "Province", .by_group = TRUE) %>%
  mutate(order = row_number()) %>% ungroup() %>%
  arrange(section_key == "OTHER", section_name, order)

dups <- opts %>% count(section_key, toupper(label)) %>% filter(n > 1)
if (nrow(dups)) stop("Duplicate labels within a section: ", paste(dups[[2]], collapse = ", "))

write.csv(opts %>% select(section_key, section_name, label, psgc10, kind), 
          file.path("data", "form_lgu_options.csv"), row.names = FALSE, fileEncoding = "UTF-8")

sections <- split(opts, factor(opts$section_name, levels = unique(opts$section_name)))
json <- paste0("{\n", paste(vapply(names(sections), function(nm) {
  labs <- sections[[nm]]$label
  paste0('  "', gsub('"', '\\\\"', nm), '": [',
         paste0('"', gsub('"', '\\\\"', labs), '"', collapse = ", "), ']')
}, character(1)), collapse = ",\n"), "\n}\n")
writeLines(enc2utf8(json), file.path("tools", "form_lgu_options.json"), useBytes = TRUE)

message(sprintf("%d sections, %d options (%d provinces + 1 HUC/NCR section).",
                length(sections), nrow(opts), nrow(prov)))
