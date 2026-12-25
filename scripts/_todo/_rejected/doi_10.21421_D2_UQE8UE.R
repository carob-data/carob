# R script for "carob"
# license: GPL (>=3)

## REJECTED
# The title, abstract and dates describe a groundnut rosette trial in Malawi, but both
# uploaded files are a pigeonpea variety trial. The trial year is therefore unknown, the
# Fusarium wilt score is the same for all 21 plots, and no plot area is reported.

## NEW VARIABLES
# seeds_per_pod: number of seeds per pod (count)

carob_script <- function(path) {

"
Reaction of selected medium duration breeding lines to groundnut rosette disease in Malawi during the year 2017

Research work carried out to identify promising groundnut breeding lines with resistance to groundnut rosette disease. The experiment was carried out in Chitedze research station during the 2016-2017 growing season. The infector row technique was used to induce a high disease pressure. At sowing time, one infector row of susceptible cultivar was sown after every two contiguous rows of test lines, such that every test row was adjacent to one infector row. Six weeks before planting on the field, a large number of seedlings were raised in the green house and inoculated with Groundnut Rosette Virus (GRV), using a greenhouse culture of viruliferous aphids, which had been reared on GRV-infected plants. These were then transplanted into the infector rows at 1.5-2 m spacing.  Each test line was assessed for disease incidence at 8 weeks and 12 weeks after sowing. The total number of plants in each plot and the number of plants showing rosette symptoms with severe stunting are counted and percentage of disease incidence computed. Plants showing severe symptoms are stunted and bushy in appearance due to reduced internodes length. Leaves of the infected plants are reduced in size and the plants do not produce pods. Breeding lines were considered resistant when no susceptible plants were found within the complete entry (0% incidence), highly susceptible when no resistant plants were present (100% incidence) and moderately resistant when at least one plant within the entry has mild symptoms (< 10% incidence).
"

issues <- "
	Title, abstract and dates describe a groundnut rosette trial; both uploaded files are a pigeonpea variety trial. The two files agree with each other, so the data were read as the pigeonpea trial they are, and nothing from the deposit's description was used. ICRISAT should be asked which trial these files belong to.
	The year is therefore unknown; the dates in the metadata belong to the groundnut trial.
	The Fusarium wilt score is 1, the lowest score of the 1-3 scale, for all 21 plots, so there was no wilt and the variable has no variation.
	Grain weight of replication 1 (2.6-10.7) is in kg per plot and of replications 2 and 3 (2225-10439) in g.
	The coordinates are the centre of the bounding box in the Dataverse metadata, which is a point at Chitedze Research Station; it may describe the groundnut trial rather than this one.
"

notes <- "
	Pigeonpea regional variety evaluation at Chitedze Research Station, Malawi: 7 varieties (ICPL 87091, ICPL 86012, ICEAP 00660/3, ICEAP 01284, ICEAP 01130/3, ICEAP 00612, ICEAP 01107/1) in 3 replications, 21 plots.
	The 100-seed weight is in g (the description file says g/plot, which does not fit values of 10.9 to 13.9).
	NOT PROCESSED: Treatment, a code from 1 to 7 that matches Variety Name one to one.
	NOT PROCESSED: GWPT_Wgh_g (grain weight per plot) and PST_Count_plnt (plants per plot), because the plot area is unknown.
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
		response_vars = "flowering_days;maturity_days;plant_height;seed_weight;disease_severity",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 50
	)

	f <- ff[basename(ff) == "Data file of Regional variety evaluation data..xlsx"]
	r <- carobiner::read.excel(f)

	d <- data.frame(
		country = "Malawi",
		adm1 = "Central",
		adm2 = "Lilongwe",
		location = "Chitedze",
		trial_id = "1",
		plot_id = as.character(r[["Plot No"]]),
		rep = as.integer(r[["Replication number"]]),
		crop = "pigeon pea",
		variety = trimws(r[["Variety Name"]]),
		flowering_days = as.numeric(r$FLOW50_Count_days),
		maturity_days = as.numeric(r$MT_Count_days),
		plant_height = as.numeric(r$PHT_Avg_cm),
		seeds_per_pod = as.numeric(r$SPP_Count_SeedPod),
		seed_weight = as.numeric(r$SWT_Wgh_g) * 10,
		disease = "fusarium wilt",
		disease_severity = as.character(as.integer(r$FW_Comp_Pct)),
		severity_scale = "1-3",
		on_farm = FALSE,
		is_survey = FALSE,
		# the centre of the bounding box given in the Dataverse metadata
		latitude = -13.98216,
		longitude = 33.63707,
		geo_from_source = TRUE,
		geo_uncertainty = 1000,
		geo_source = "Dataverse metadata"
	)
	d$treatment <- d$variety

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
