# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# seeds_per_pod: seeds per pod (count)
# plant_stand: final plant stand per plot (plants/plot; plot area unknown)
# grain_weight_plot: grain weight per plot (g/plot; Rep 1 converted from kg/plot)

carob_script <- function(path) {

"
Reaction of selected medium duration breeding lines to groundnut rosette disease in Malawi during the year 2017

Research work carried out to identify promising groundnut breeding lines with resistance to groundnut rosette disease. The experiment was carried out in Chitedze research station during the 2016-2017 growing season. The infector row technique was used to induce a high disease pressure. At sowing time, one infector row of susceptible cultivar was sown after every two contiguous rows of test lines, such that every test row was adjacent to one infector row. Six weeks before planting on the field, a large number of seedlings were raised in the green house and inoculated with Groundnut Rosette Virus (GRV), using a greenhouse culture of viruliferous aphids, which had been reared on GRV-infected plants. These were then transplanted into the infector rows at 1.5-2 m spacing.  Each test line was assessed for disease incidence at 8 weeks and 12 weeks after sowing. The total number of plants in each plot and the number of plants showing rosette symptoms with severe stunting are counted and percentage of disease incidence computed. Plants showing severe symptoms are stunted and bushy in appearance due to reduced internodes length. Leaves of the infected plants are reduced in size and the plants do not produce pods. Breeding lines were considered resistant when no susceptible plants were found within the complete entry (0% incidence), highly susceptible when no resistant plants were present (100% incidence) and moderately resistant when at least one plant within the entry has mild symptoms (< 10% incidence).
"

	issues <- "
	REJECT CANDIDATE: Dataverse title/abstract are groundnut rosette 2017; uploaded files are pigeonpea trial.
	Confirm with ICRISAT or reject; processed as the deposited pigeonpea workbook only.
	Plot area unknown; grain_weight_plot and plant_stand cannot convert to kg/ha or plants/ha.
	Rep 1 GWPT_Wgh_g (2.6-10.7) looks like kg/plot; Reps 2-3 (2225-10439) look like g/plot — Rep 1 ×1000.
	Fusarium wilt score is 1 on every row (no variation). Dataverse dates omitted (may refer to groundnut trial).
	"

	notes <- "
	Missing: yield, yield_part, yield_moisture, irrigated, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	Deposited file is a pigeonpea variety trial (7 ICEAP/ICPL × 3 reps) attributed to Chitedze, Malawi.
	100-seed weight (docx wrongly says g/plot) ×10 for seed_weight. Coords: Chitedze gazetteer (not bbox).
	Not processed: Treatment: numeric codes 1-7 matching Variety Name 1-to-1.
	"

	uri <- "doi:10.21421/D2/UQE8UE"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "disease_severity;plant_height;flowering_days;maturity_days;seed_weight",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 50,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data file of Regional variety evaluation data..xlsx"]
	r <- carobiner::read.excel(f)

	variety <- trimws(r[["Variety Name"]])
	rep <- as.integer(r[["Replication number"]])
	# Rep 1 values (2.601-10.655) are in kg/plot while Reps 2-3 (2225-10439) are in g/plot
	gw <- as.numeric(r$GWPT_Wgh_g)
	gw <- ifelse(rep == 1L, gw * 1000, gw)

	d <- data.frame(
		country = "Malawi",
		adm1 = "Lilongwe",
		location = "Chitedze",
		crop = "pigeon pea",
		variety = variety,
		treatment = variety,
		rep = rep,
		plot_id = as.character(r[["Plot No"]]),
		flowering_days = as.numeric(r$FLOW50_Count_days),
		maturity_days = as.numeric(r$MT_Count_days),
		plant_height = as.numeric(r$PHT_Avg_cm),
		plant_stand = as.numeric(r$PST_Count_plnt),
		seeds_per_pod = as.numeric(r$SPP_Count_SeedPod),
		# 100-seed weight in g (docx mistakenly says g/plot), multiplied by 10 for 1000-seed weight
		seed_weight = as.numeric(r$SWT_Wgh_g) * 10,
		grain_weight_plot = gw,
		disease = "fusarium wilt",
		disease_severity = as.character(as.integer(r$FW_Comp_Pct)),
		severity_scale = "1-3",
		stress = "disease",
		trial_id = "1",
		on_farm = FALSE,
		is_survey = FALSE,
		# Chitedze Research Station gazetteer (Dataverse bbox not used in d)
		longitude = 33.654,
		latitude = -13.985,
		geo_uncertainty = 2000,
		geo_source = "gazetteer",
		geo_from_source = FALSE
	)

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
