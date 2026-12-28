# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# inoculation_method: how the actinomycete was applied
# foc_code: code (1 or 2) for soil without or with the wilt pathogen
# wilt_reduction: reduction of wilt incidence relative to the control (%)
# actinomycetes_log10: actinomycetes in the soil (log10 CFU/g soil)

carob_script <- function(path) {

"
Data on evaluation of actinomycete isolates obtained from herbal vermi compost for the biological control of fusarium wilt of Chickpea

Five most promising FOC antagonistic isolates (CAI-24, CAI-121, CAI-127, KAI-32 and KAI-90) were characterized for the production of siderophore, cellulase, protease, hydrocyanic acid (HCN), indole acetic acid (IAA) and antagonistic potential against Rhizoctonia bataticola, which causes dry root rot in chickpea (three strains viz. RB-6, RB-24 and RB-115) and sorghum (one strain). All of the five FOC antagonistic isolates produced siderophore and HCN, four of them (except KAI-90) produced IAA, KAI-32 and KAI-90 produced cellulase and CAI-24 and CAI-127 produced protease. In the dual-culture assay, three of the isolates, CAI-24, KAI-32 and KAI-90, also inhibited all three strains of R. bataticola in chickpea, while two of them (KAI-32 and KAI-90) inhibited the tested strain in sorghum. When the FOC antagonistic isolates were evaluated further for their antagonistic potential in the greenhouse and wilt sick field conditions on chickpea. The five most potential antagonistic actinomycetes from the in vitro and greenhouse studies were further evaluated individually for their antagonistic potential in Fusarium-infested field at ICRISAT. The field was maintained as wilt sick plot since 1980. Actinomycete isolate was inoculated by four different methods. Thus, the combination of actinomycete isolates x four methods of inoculation constituted 20 independent treatments in addition to one positive control, where no actinomycete was inoculated. Each treatment was replicated three times in randomized complete block design (RCBD). Chickpea seeds of a Fusarium wilt highly susceptible cultivar JG-62 were surface-sterilized with sodium hypochlorite (2.5% for 5 min) and rinsed with sterilized water (eight times) before being sown into the field. Incidence of Fusarium wilt disease (number of plants showing wilt symptoms to total number of plants in a plot) was recorded on 17, 21, 24 and 28 DAS till the susceptible check showed 100% mortality. Actinomycete population was also enumerated, as explained earlier, from the rhizosphere soils at 28 DAS for all the treatments.
"

issues <- "
	The paper has the field trial in 2009-10 (used); Dataverse has 14 October to 25 December 2010.
	The metadata does not explain foc_code; 1 is probably without, and 2 with, the wilt pathogen.
	The populations of the greenhouse trial have no inoculation method.
"

notes <- "
	Biological control of fusarium wilt of chickpea with 5 actinomycetes: field trial (wilt-sick plot) and greenhouse trial, ICRISAT Patancheru.
	The pathogen is Fusarium oxysporum f. sp. ciceri.
	The disease data are the reduction of wilt relative to the control, not the incidence (Figures 1 and 3 of the paper).
	The control had 100% wilt within 20 days after sowing, in both trials (paper).
	Treatment 1 to 5 in the greenhouse file are inoculation methods (explained in the paper); the data are means over replications.
	Season, design, spacing and inoculation methods are from the paper.
	Populations are at 28 days (field; replications 1 and 2) and at the end of the greenhouse trial (6 replications); 0 for the controls.
	Coordinates are the center of field BIL 2C as outlined on the Google map linked in the dataset description.
	MISSING: yield, planting and harvest day, fertilizer, irrigation.
	NOT PROCESSED: Enzymatic activities and secondary metabolite.xlsx (laboratory).
"

	uri <- "doi:10.21421/D2/5FRCLM"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = "doi:10.1016/j.cropro.2011.03.006",
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "inoculant;inoculation_method",
		response_vars = "wilt_reduction;actinomycetes_log10",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "Copy of Evaluation of five potential antagonistic actinomycetes.xlsx"]
	f2 <- ff[basename(ff) == "Population of the actinomycetes at the end of the field.xlsx"]
	f3 <- ff[basename(ff) == "Evaluation of five most potential antagonistic.xlsx"]
	f4 <- ff[basename(ff) == "Population of the actinomycetes at the end of greenhouse.xlsx"]

	r1 <- carobiner::read.excel(f1, fix_names=TRUE, na="NA")
	r2 <- carobiner::read.excel(f2, fix_names=TRUE, na="NA")
	r3 <- carobiner::read.excel(f3, fix_names=TRUE, na="NA")
	r4 <- carobiner::read.excel(f4, fix_names=TRUE, na="NA")

	method <- data.frame(
		code = c("M1", "M2", "M3", "M4", "1", "2", "3", "4", "5"),
		inoculation_method = c("seed", "sprouted seed", "soil at sowing", "soil after emergence",
			"soil before sowing", "seed", "sprouted seed", "soil at sowing", "soil after emergence")
	)

	wilt <- data.frame(
		inoculant = trimws(r1$Isolate),
		code = trimws(r1$Treatment),
		rep = as.integer(r1$Replication.number)
	)
	pop <- data.frame(
		inoculant = gsub(" ", "-", trimws(r2$Treatment)),
		code = trimws(r2$Method),
		rep = as.integer(r2$Replication.number),
		actinomycetes_log10 = r2$Log
	)
	field <- merge(wilt, pop, by=c("inoculant", "code", "rep"), all=TRUE)
	field$trial_id <- "field"

	pots <- unique(data.frame(
		inoculant = trimws(r3$Isolate),
		code = as.character(r3$Treatment)
	))
	pots$trial_id <- "greenhouse"

	potpop <- data.frame(
		inoculant = gsub(" ", "-", trimws(r4$Treatment)),
		foc_code = as.integer(r4$FOC),
		rep = as.integer(r4$Replication),
		actinomycetes_log10 = r4$Log,
		trial_id = "greenhouse"
	)

	x <- carobiner::bindr(field, pots, potpop)
	x$inoculation_method <- method$inoculation_method[match(x$code, method$code)]
	is_field <- x$trial_id == "field"
	control <- x$inoculant == "Control"

	d <- data.frame(
		record_id = seq_len(nrow(x)),
		country = "India",
		adm1 = "Telangana",
		adm2 = "Medak",
		location = "Patancheru",
		site = ifelse(is_field, "ICRISAT field BIL 2C", "ICRISAT greenhouse"),
		longitude = ifelse(is_field, 78.2553, 78.275),
		latitude = ifelse(is_field, 17.4945, 17.511),
		geo_from_source = is_field,
		geo_uncertainty = ifelse(is_field, 100, 2000),
		geo_source = ifelse(is_field, NA, "LLM memory"),
		trial_id = x$trial_id,
		rep = x$rep,
		crop = "chickpea",
		variety = "JG-62",
		treatment = ifelse(is.na(x$inoculation_method), x$inoculant, paste(x$inoculant, x$inoculation_method, sep="; ")),
		inoculant = ifelse(control, "none", x$inoculant),
		inoculated = !control,
		inoculation_method = ifelse(control, "none", x$inoculation_method),
		foc_code = x$foc_code,
		season = ifelse(is_field, "rabi", NA),
		planting_date = ifelse(is_field, "2009", NA),
		row_spacing = ifelse(is_field, 30, NA),
		plant_spacing = ifelse(is_field, 10, NA),
		stress = "disease",
		disease = "fusarium wilt",
		actinomycetes_log10 = x$actinomycetes_log10,
		yield_part = "none",
		on_farm = FALSE,
		is_survey = FALSE
	)

	days <- c(17, 21, 24, 28)
	w <- r1[, paste0("DAS.", days)]
	d1 <- data.frame(
		record_id = d$record_id[match(paste("field", wilt$inoculant, wilt$code, wilt$rep), paste(x$trial_id, x$inoculant, x$code, x$rep))],
		DAP = as.integer(rep(days, each=nrow(r1))),
		wilt_reduction = unlist(w, use.names=FALSE)
	)
	d2 <- data.frame(
		record_id = d$record_id[match(paste("greenhouse", trimws(r3$Isolate), r3$Treatment), paste(x$trial_id, x$inoculant, x$code))],
		DAP = as.integer(r3$Days),
		wilt_reduction = r3$DAS
	)
	dlong <- rbind(d1, d2)
	stopifnot(!anyNA(dlong$record_id))
	dlong <- dlong[!is.na(dlong$wilt_reduction), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
