#'
#' Data dictionary for columns names
#'
#'


n_labs <- 28
#redcap_events <- c("iv_arm_1", "fv_001_arm_1", "fv_002_arm_2", "iv_pre_arm_1")

`%not_in%` <- Negate(`%in%`)

#Data dictionary for the biomarkers from the UAB Hospital Labs
units_dict_labs <- list(names = c("Sodium", "Potassium", "Chloride", "Bicarbonate", "AGAP", "Glucose Level", "BUN", "Creatinine", "GFR Calc",
                            "Calcium", "Adjusted Calcium", "Albumin", "Phos", "Chol", "Tg", "HDL", "LDL", "HGB A1C", "eAG", "Insulin",
                            "CSF Glucose", "CSF Protein", "CSF WBC Ct", "CSF RBC Ct", "CSF Polys", "CSF Mono", "CSF Lymphs", "CSF XANTH", "CSF Cell Ct Com", "CSF Color", "CSF Clarity", "CSF Pathologist Review"),

                  redcap_labels = c("sodium",	"potas",	"chlor",	"bicarb",	"agap",	"glucose",	"bun",	"creat",	"gfr",
                             "calc",	"adj_calc",	"albu",	"phos",	"chol",	"tg",	"hdl",	"ldl",	"hgb",	"eag",	"insln",
                             "csfg",	"csfp",	"csfwbc",	"csfrbc", "csfpoly", "csfmono", "csflymp",	"csfx",	"csfcell",	"csfcolor",	"csfclar", "csfpath"),

                  numeric_lab = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE,
                                  TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE,
                                  TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE),

                  units = rep("", n_labs),  #The units, currently just defaults to blank

                  clean_up_list_names = c("ADCID", "record_id", "labs_dates", "labs_df"),

                  lab_name_cleanup = data.frame(old_name = c("Insulin Level", "eGFRcr"),
                                                new_name = c("Insulin", "GFR Calc")))


#Data dictionary for labs going into redcap
redcap_dict_labs <- list(df_size = 4,
                         redcap_header = "lab_",   #The header the redcap column names start with
                         redcap_link = "_tst_",
                         redcap_col_tails = c("dt", "val", "unt", "lvl"),   #The tails for date, value, unit and level

                         processed_list_col_tails = c("date_curr", "value_curr", "units_curr", "level_curr"))
                         #The processsed_list_col_tails portion is used in the `process_labs_row` function to populate the outgoing dataframe





#Specimens data dictionary

names_dict_spec <- list(spec_names = c("Buffy Coat", "Buffy.Coat", "CSF", "DNA", "PAXgene", "PBMC", "Plasma", "Serum", "Urine"),
                        spec_redcap_labels = c("buffy", "buffy", "csfl", "dna", "pax", "pbmc", "plasma", "serum", "urine"),
                        count_tail = "count",
                        date_tail = "dt")


#Common redcap fields
redcap_dict <- list(adrc_key = "adc_sub_id",
                    redcap_key = "record_id",
                    subj_event = "subject_data_arm_1",
                    visit_event = "visit_info_arm_1",
                    event_col = "redcap_event_name",
                    visit_col = "redcap_repeat_instance",
                    date_valid = "a1_form_dt"
)
