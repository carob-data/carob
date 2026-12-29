
carob_script <- function(path) {

"
Dataset for: Genomic selection for resistance to LB in population LBHTC2  Intermediate Trials

In the 2020-2021 season, these 500 clones were sown in intermediate trials in the localities of Oxapampa, Huanuco, 9°48′06″S, 2500 masl and Huancayo, 12º07'S, 3280 masl, under the 30x20 row-column design (John 1989), with two replications of 10 plants each. The late blight control was with two applications of the contact fungicide Mancozeb, up to 100% of the emergence of the plants, the damage by the disease was evaluated from 35 days after sowing to 85 days, with intervals of 7 days, carrying out 7 evaluations, then the rAUDPC values were calculated https://doi.org/10.4160/9789290603917, at harvest the number and weight of commercial and non-commercial tubers were taken (https: //research.cip.cgiar .org / potato knowledge / yield.php). These experiments are within the Excellence platform in Breeding (https://excellenceinbreeding.org/module1), product design, and management module. The data analysis was performed using the mixed model analysis, which makes spatial corrections to obtain the BLUPs (best linear unbiased predictions) of late blight resistance measured through the area under the disease progress curve relative (rAUDPC) and Marketable tuber yield unadjusted yield per hectare (MTYNA). The combined analysis of the three localities was carried out, estimating the predicted values and the selection indices of the clones. The combined analysis of the three locations shows us rAUDPC values ranged between 0.000 and 0.263 for tested clones. 81.708% of the clones presented rAUDPC values less than 0.037 (Kory resistant control value) (Figure 1), while the susceptible check Yungay had an rAUDPC value of 0.257. MTYNA means varied from 3.85 to 35.73 t / ha, with an average of 20.22 t / ha higher than those of the controls, which varied from 7.29 to 19.55 t / ha. 150 clones with a high level of late blight resistance, tuber yield larger than Yungay's, and good agronomic characteristics (skin color and tuber shape) were selected.  The rAUDPC values of the selected clones varied from 0.000 to 0.064, with an average of 0.015, the yields under the pressure of the disease ranging between 14.76 and 35.73 t / ha with an average of 25.34 t / ha.
"

issues <- "
	Huancayo, plots 103 and 324: the weight of the non-marketable tubers is 49.55 and 170.15 kg from 10 plants, which is impossible. yield and yield_adj are missing for these plots.
	Huanuco has one plot with 80 harvested plants (10 were planted), and Oxapampa has one plot with a yield but no harvested plants. yield_adj and plants_lost are missing for these plots.
	yield_adj is very high for plots with only one or two harvested plants (up to 371 t/ha); kept as reported.
"

notes <- "
	yield and yield_marketable are the observed yields (TbYldNAj, MTYNA).
	yield_adj is the source's yield adjusted for missing plants (TTYA), that is weight per harvested plant x 33,333 plants/ha. The observed yields are for 37,037 plants/ha (10 plants in 2.7 m2), so yield_adj is 10% lower than yield if there are no missing plants.
	NOT PROCESSED: marketable yield adjusted for missing plants (MTYA).
"

  uri <- "doi:10.21223/B7HWWH"
  group <- "varieties_potato"
  
  ff <- carobiner::get_data(uri, path, group)
  
  meta <- carobiner::get_metadata(uri, path, group, major = 2, minor = 0,
    data_organization = "CIP",
    publication = NA,
    project = NA,
    design = "row-column",
    data_type = "experiment",
    treatment_vars = "variety",
    response_vars = "yield;yield_marketable;disease_severity",
    notes = NA,
    carob_contributor = "Maryam Yahya",
    carob_LLM = "Claude Opus 5.6",
    carob_date = "2026-09-23",
    carob_completion = 80,
    carob_effort = 3.0
  )
  
  f2 <- ff[basename(ff) == "01_LBHTC2-HUANCAYO 2020-2021_data.xlsx"]
  f5 <- ff[basename(ff) == "02_LBHTC2-HUANCAYO 2020-2021_data.xlsx"]
   # mine has a space before the extension
  f8 <- ff[grep("03_LBHTC2-OXAPAMPA 2020-2021_data..xlsx", basename(ff))]
  
  r2 <- carobiner::read.excel(f2)
  r5 <- carobiner::read.excel(f5)
  r8 <- carobiner::read.excel(f8)

  ## Add location
  r2$location <- "Huancayo"
  r5$location <- "Huanuco"
  r8$location <- "Oxapampa"
  
  r <- carobiner::bindr(r2, r5, r8)
#  names(r) <- trimws(names(r))

 geo <- data.frame(
    location = c("Huancayo", "Huanuco", "Oxapampa"),
    latitude = c(-12.0651, -9.9306, -10.5775),
    longitude = c(-75.2049, -76.2421, -75.4022),
    geo_from_source = FALSE,
    planting_date = c("2020-11-16", "2020-10-08", "2020-10-07"),
    harvest_date = c("2021-04-26", "2021-03-11", "2021-01-27")
  )

r$record_id <- seq_len(nrow(r))
d <- data.frame(
    trial_id = paste0("B7HWWH_", r$location),
    plot_id = as.character(r$ID),
    rep = as.integer(r$Rep),
    variety = r$Genotype,
    location = r$location,
    country = "Peru",
    crop = "potato",
    on_farm = FALSE,
    is_survey = FALSE,
    irrigated = NA,
    yield_part = "tubers",
    yield = r$TbYldNAj * 1000,
    yield_marketable = r$MTYNA * 1000,
    yield_adj = r$TTYA * 1000,
    # 10 tubers planted in 2.7 m2 (10 * TTWP / TbYldNAj)
    seed_density = 10 * 10000 / 2.7,
    plants_lost = 100 * (1 - r$NPH / 10),
    yield_moisture = NA,
    yield_isfresh = TRUE,
    AUDPC = r$AUDPC,
    rAUDPC = r$rAUDPC,
    N_fertilizer = NA,
    P_fertilizer = NA,
    K_fertilizer = NA,
   record_id = r$record_id
  )
  
  # impossible weight of non-marketable tubers, see issues
  i <- d$location == "Huancayo" & d$plot_id %in% c("103", "324")
  d$yield[i] <- d$yield_adj[i] <- NA
  # number of harvested plants is 80 or 0, see issues
  i <- which(r$NPH > 10 | (r$NPH == 0 & r$TTWP > 0))
  d$yield_adj[i] <- d$plants_lost[i] <- NA
  d <- merge(d, geo, by = "location", all.x = TRUE)
 
  lb_cols <- c("LB1", "LB2", "LB3", "LB4", "LB5", "LB6", "LB7", "LB8")
  lon <- r[, c("record_id", lb_cols)]
  
  d_long <- reshape(lon, varying = lb_cols, v.names = "disease_severity", timevar = "DAP",
    times = as.integer(c(35, 42, 49, 56, 63, 70, 77, 85)), direction = "long")
  d_long <- d_long[!is.na(d_long$disease_severity), ]
  
  d_long$id <- NULL   
  d_long$order <- as.integer(d_long$DAP)
  d_long$disease_severity <-as.character(d_long$disease_severity)
  d_long$severity_scale <- "0-100"
  
  d_long <- merge(d_long, d[, c("record_id", "planting_date")], by = "record_id")
  d_long$date <- as.character(as.Date(d_long$planting_date) + d_long$DAP)  
  d_long$planting_date <- NULL
  
  carobiner::write_files(path, meta, d, long = d_long, issues=issues, notes=notes)
}
