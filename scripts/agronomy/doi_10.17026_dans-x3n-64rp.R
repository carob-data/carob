# R script for "carob"
# license: GPL (>=3)

## NOTES
# Report: de Haan et al. 2018, WPR-755 (doi:10.18174/440225); its crop means (Table 9) match the data. Dates from its Appendix 4.
# Organic system at Vredepeel 2000-2016: 6 unreplicated fields (102 field-years); 4 compost plots on 34.1a/34.2b, yields 2013-2016.
# d: 151 records (106 main crops, 12 compost-plot crops, 33 green manures); long: soil N-min, soil P (CaCl2, P-AL), nematodes, manure, groundwater.
# Only the xlsx is used; the csv files are lower-precision exports of its sheets and lose the cell colours.
# yield: gross fresh main product (column M); yield_marketable: column G (barley at 15% moisture); yield_dry: column G of forage crops (kg DM/ha).
# Grass-clover is perennial ryegrass with white clover (paper 2.1.3.3), measured as one crop: crop "rye grass", intercrops "white clover".

## ISSUES
# Averaged cells (fill colour accent 6 in GEWAS, incl. 2010 34.2b barley yield) set NA; positions typed in, all 222 checked against the xlsx colours.
# Yellow and orange cells in GEWAS are not explained in the legend; values kept.
# 2004: identical yields and contents for maize on 32.2a/33.1a and barley on 33.2b/34.1a; kept.
# 2009 32.2a and 2010 32.1b are grass-clover in the data, lucerne in the paper (Table 9, Appendix 4). Data kept.
# Green manure fields in 2002 (data: 32.1b, 32.2a, 33.1a, 34.1a) differ from Appendix 4 (no 34.1a, adds 33.2b).
# 2005 32.1b: data gives barley-pea green manure; paper says it was grown before the broccoli. Dates of Appendix 4 used.
# Paper's pea mean (4.8 t/ha, 10 years) does not match the 10 pea yields in the data (4.4 t/ha).
# Pea/bean double crops (2000-2003): manure attached to the pea record, November soil sampling to the bean record; irrigation (per field-year) to both.
# Compost plots 2011-2012 and 34.1a 2013 have no measurements; kept (yield NA) for their compost history.
# Manure month "0.03" (2007 33.2b) left NA; solid manure listed as injected (BI) in 3 cases; kept.
# Manure contents may include averages per manure type (legend in MEST, cells not marked); used as given.
# OM_amount: 1 m3 slurry or vinasse taken as 1000 kg; solid manure listed in m3/ha taken as t/ha.
# K_organic up to 513 kg/ha (vinasse + manure, e.g. 2007 leek) is above the terminag limit; kept.
# 6 slightly negative groundwater nitrate values (to -0.025 mg N/L); kept.
# 82 nematode counts are not integers (averages of samples?); kept as numeric. Unit of Heterodera J2 not stated.
# 2012 soil values often end in .5 (mean of two samples?); kept.
# Soil B: 2004 values look like mg/kg, later ones ug/kg (as labelled); converted accordingly. Check.
# P-AL 166-245 mg P/kg (38-56 mg P2O5/100 g) is above the terminag soil_P limit; high but usual for P-AL on Dutch sandy soils. Kept.
# Paper: borax 10 kg/ha on all crops, rock salt, Epsom salt and Mn on some; years not stated, not stored. Add?
# Assumed dates (italic in Appendix 4) left NA; 7 perennial crops harvested > 1 year after planting.

## NEW VARIABLES
# yield_N, yield_P, yield_K: N, P, K content of main product where no organ term fits (broccoli, bean pods, maize silage, lucerne; P of root crops), mg/g DM (checked: tuber_*, grain_*, leaf_*, root_N, root_K used where they fit)
# residue_removed: by-product or green manure removed from the field (checked: residue_prevcrop_used, previous_crop_residue_management = previous crop)
# grain_moisture: barley and triticale grain moisture at harvest, % (checked: yield_moisture = moisture the yield is expressed at)
# sugar_extractability: sugar beet extractability ("winbaarheid"), % (checked: sugar_content)
# tenderometer: pea tenderometer (TM) value (checked: none)
# hectolitre_weight: barley hectolitre weight, kg/hl (checked: soil_bd, specific_gravity = tubers)
# tare: carrot tare, % of gross weight (checked: none)
# class1: broccoli yield in class 1, % (checked: yield_marketable)
# compost_amount: compost applied, kg/ha fresh (checked: OM_amount, OM_type in long table)
# soil_SOM_NIRS: soil organic matter by NIRS, % (checked: soil_SOM = loss on ignition here)
# soil_P_Pw: Pw value (water extractable P), mg P2O5/L soil (checked: soil_P with soil_P_method, one method per record)
# soil_K_index: Dutch K-getal (checked: soil_K, soil_K_exch)
# soil_sampling: soil N-min sampling time: spring, after harvest, November (checked: soil_sample_date, date; dates not given)
# cyst_count, cyst_juveniles: Globodera/Heterodera cysts per 500 ml soil and live juveniles in them (checked: pest_incidence)
# sampling_point: groundwater tube or sampling point (checked: sample_id = one sample, well_type, well_depth)
# OM_N, OM_NH4, OM_P, OM_K, OM_OM: total N, mineral N, P, K and organic matter in manure, kg per m3 or t (checked: N_organic etc. = kg/ha)
# OM_date: month(s) of manure application, "yyyy-mm;yyyy-mm" (checked: fertilizer_date = inorganic)

## NOT PROCESSED
# OVERZICHT, OVERZICHT COMPOST: copies of other sheets, sums, ratios and averages.
# GEWAS: relative yield (H), fixed OM and humification factors (X-AC, AK-AN), DM production, NPK removal, N fixation, EOS, N in residues (computed).
# GEWAS quality: astilbe yield > 4 eyes, nursery quality 1+2 (single records); maize "vocht%"/"ds%" (DM of quality sample).
# BODEM: N-min sums, "Pw berekend", second P-CaCl2 ("P-PAE alg"), C/N, C/S, NLV, SLV, S-aanvoer, "bodemleven", Ca in kg/ha.
# MEST: NH3 loss, humification and N efficiency factors, effective N, N use norm, deposition and seed N (fixed values).
# NAWERKING: modelled N mineralisation (MINIP). NEERSLAGOVERSCHOT: rainfall (Mar-Mar), evaporation, precipitation surplus.
# NO3 GRONDWATER and GRONDWATERSTAND: field means and leaching corrections (derived); Grafiek_grondwaterstand.jpg (same data).
# OS 1998-2016: SOM 1988-1999 (before this system); 2000-2016 identical to BODEM.
# Paper: monthly rainfall (Vredepeel) and temperature (Volkel, 20 km) tables; N2O emissions (not in the data).


carob_script <- function(path) {

"
Biologische teelt op een zuidelijke zandgrond: opbrengst, bemesting, bodemkwaliteit en stikstofverliezen

In deze dataset en het bijbehorende rapport worden de resultaten van het biologische bedrijfssysteem op WUR-proeflocatie Vredepeel in de periode 2001-2016 gepresenteerd met focus op gewasopbrengst, bodemkwaliteit, bemesting en stikstofuitspoeling.Het biologisch systeem heeft opbrengsten die gemiddeld 6% onder het streven liggen, een goede bodemvruchtbaarheid en een nitraatconcentratie in het grondwater onder de norm van de nitraatrichtlijn. De nutriëntenoverschotten van stikstof, fosfaat en kali zijn hoger dan de streefwaarde. De opbrengsten liggen gemiddeld ruim onder die van de gangbare teelt door het optreden van ziekten en plagen. Veranderingen in opbrengst, bodemkwaliteit en uitspoeling in de periode 2000-2016 zijn niet met metingen vastgesteld behalve een stijging in organisch stofgehalte. Hierdoor kan ook niet aangetoond worden dat door biologische landbouw de bodemkwaliteit verbetert en ecosysteemdiensten verbeteren. Onduidelijk is hoe het biologisch systeem tot een lage uitspoeling komt bij een relatief hoge stikstof- en organische stofaanvoer. Nader onderzoek is hiervoor nodig.
"

	uri <- "doi:10.17026/dans-x3n-64rp"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "WUR",
		publication = "doi:10.18174/440225",
		project = "Bodemkwaliteit op zand",
		design = "farming system; 6 unreplicated fields, one per rotation crop; 4 compost plots on 2 fields",
		data_type = "experiment",
		treatment_vars = "compost_amount",
		response_vars = "yield;yield_marketable;yield_dry;fwy_residue;dmy_residue;soil_SOM;soil_N_min_total;water_NO3;pest_incidence",
		notes = NA,
		carob_contributor = "Stella Muthoni",
		carob_LLM = "Claude Opus 5.5",
		carob_date = "2026-12-03",
		carob_completion = 85,
		carob_effort = 1
	)

	f1 <- ff[basename(ff) == "Data rapport Bodemkwaliteit op zand 2000-2016_Biologisch_Definitief.xlsx"]

	r1a <- carobiner::read.excel(f1, sheet="ReadMe", col_names=FALSE)                                         # link to the report only
	r1b <- carobiner::read.excel(f1, sheet="OVERZICHT", col_names=FALSE, col_types="text")                    # summary; copies of the other sheets and averages
	r1c <- carobiner::read.excel(f1, sheet="OVERZICHT COMPOST", col_names=FALSE, col_types="text")            # summary of compost plots; copies of GEWAS and MEST
	r1d <- carobiner::read.excel(f1, sheet="GEWAS", skip=7, col_names=FALSE, col_types="text")               # yields, dry matter and NPK contents per field and year
	r1e <- carobiner::read.excel(f1, sheet="BODEM", skip=7, col_names=FALSE, col_types="text", na=c("", "< 1", "<1", "<6"))   # soil mineral N and soil fertility; "<" values are below detection
	r1f <- carobiner::read.excel(f1, sheet="NEMATODEN", skip=7, col_names=FALSE, col_types="text")           # plant-parasitic nematodes (Jan/Feb samples)
	r1g <- carobiner::read.excel(f1, sheet="MEST", skip=7, col_names=FALSE, col_types="text")                # organic manure applications and contents
	r1h <- carobiner::read.excel(f1, sheet="NAWERKING", col_names=FALSE, col_types="text")                    # modelled N mineralisation (MINIP)
	r1i1 <- carobiner::read.excel(f1, sheet="NO3 GRONDWATER", range="B116:X134")                            # groundwater nitrate per tube and date, winters 2012-13 to 2016-17
	r1i2 <- carobiner::read.excel(f1, sheet="NO3 GRONDWATER", range="B138:AK186")                           # groundwater nitrate per sampling point and date, winters 2000-01 to 2008-09
	r1j <- carobiner::read.excel(f1, sheet="NEERSLAGOVERSCHOT", skip=7, col_names=FALSE, col_types="text")   # rainfall, irrigation, evaporation per field and year
	r1k <- carobiner::read.excel(f1, sheet="GRONDWATERSTAND", range="A19:J37")                              # groundwater depth per tube and date, winters 2015-16 and 2016-17
	r1l <- carobiner::read.excel(f1, sheet="OS 1998-2016", skip=7, col_names=FALSE, col_types="text")        # soil organic matter 1988-2016 (2000-2016 identical to BODEM)

## d1d from r1d: main crop records (Excel row = row number in r1d + 7)
	g1d <- r1d[r1d[[1]] %in% c("BIO", "BIOcompost"), ]
	# averaged cells ("gemiddelden obv andere waarnemingen"; fill colour accent 6 in the xlsx), by Excel column and row
	avg <- list(G=77, M=77, N=c(28, 36:41, 73, 74, 76:79, 82), O=73:77,
		P=c(36:44, 46, 47, 72:95, 102:105, 108:112), Q=c(36:44, 46:53, 55:95, 102:105, 108:112),
		R=c(8, 9, 12:20, 36:38, 41, 47, 57, 61, 66, 68, 73, 74, 76, 83), S=c(14, 19, 36:41, 47, 61, 73, 74, 76:79, 82, 83),
		T=c(14, 19, 36, 41, 47, 61, 73, 74, 76:78, 81:83), U=c(73, 74, 77), V=c(11, 77),
		AE=c(14, 44, 48, 55, 58, 70, 71, 73, 77, 82), AF=c(48, 55, 58, 70, 71, 73, 77, 82), AG=c(48, 55, 58, 70, 71, 73, 77, 82), AH=73)
	# quality parameters are in two label/value column pairs (I-J, K-L)
	qv <- function(lab) as.numeric(ifelse(g1d[[9]] %in% lab, g1d[[10]], ifelse(g1d[[11]] %in% lab, g1d[[12]], NA)))
	d1d <- data.frame(
		xrow = as.integer(rownames(g1d)) + 7,
		compost = g1d[[1]] == "BIOcompost",
		year = g1d[[2]],
		field = g1d[[3]],
		crop_nl = g1d[[5]],
		yield_marketable = as.numeric(g1d[[7]]),             # G: marketable yield, kg/ha (silage maize, lucerne, grass-clover in kg DM/ha)
		yield = as.numeric(g1d[[13]]),                       # M: gross fresh weight of main product, kg/ha (the only yield of the compost plots)
		yield_dm_content = as.numeric(g1d[[14]]) * 100,      # N: kg DM/kg fresh -> %
		Nc = as.numeric(g1d[[15]]),                          # O: g N/kg fresh
		P2O5c = as.numeric(g1d[[16]]),                       # P: g P2O5/kg fresh
		K2Oc = as.numeric(g1d[[17]]),                        # Q: g K2O/kg fresh
		fwy_residue = as.numeric(g1d[[18]]),                 # R: by-product (haulm, leaves, straw) fresh weight, kg/ha
		residue_dm_content = as.numeric(g1d[[19]]) * 100,    # S
		rNc = as.numeric(g1d[[20]]),                         # T: g N/kg fresh
		rP2O5c = as.numeric(g1d[[21]]),                      # U
		rK2Oc = as.numeric(g1d[[22]]),                       # V
		residue_removed = ifelse(is.na(g1d[[23]]), NA, g1d[[23]] == "ja"),   # W: by-product removed from the field
		gm = g1d[[30]],                                      # AD: green manure species
		gm_fresh = as.numeric(g1d[[31]]),                    # AE: kg fresh/ha
		gm_dmc = as.numeric(g1d[[32]]),                      # AF: kg DM/kg fresh
		gm_Nc = as.numeric(g1d[[33]]),                       # AG: g N/kg fresh
		gm_P2O5c = as.numeric(g1d[[34]]),                    # AH
		gm_K2Oc = as.numeric(g1d[[35]]),                     # AI
		gm_removed = ifelse(is.na(g1d[[36]]), NA, g1d[[36]] == "ja"),        # AJ
		sugar_content = qv("suiker%"),                       # %
		sugar_extractability = qv("WIN") * 100,              # "winbaarheid", fraction -> %
		specific_gravity = 5000 / (5000 - qv("owg")),        # from underwater weight of 5 kg tubers (g)
		tenderometer = qv(c("TM-getal", "TM")),
		hectolitre_weight = qv("HL gewicht"),                # kg/hl
		grain_moisture = qv("vocht%") * 100,                 # fraction -> %; only kept for barley and triticale below
		tare = qv("tarra%") * 100,                           # fraction -> %
		class1 = qv(c("klasse 1%", "klasse 1 %")) * 100      # broccoli yield in class 1, fraction -> %
	)
	d1d$yield_marketable[d1d$xrow %in% avg$G] <- NA
	d1d$yield[d1d$xrow %in% avg$M] <- NA
	d1d$yield_dm_content[d1d$xrow %in% avg$N] <- NA
	d1d$Nc[d1d$xrow %in% avg$O] <- NA
	d1d$P2O5c[d1d$xrow %in% avg$P] <- NA
	d1d$K2Oc[d1d$xrow %in% avg$Q] <- NA
	d1d$fwy_residue[d1d$xrow %in% avg$R] <- NA
	d1d$residue_dm_content[d1d$xrow %in% avg$S] <- NA
	d1d$rNc[d1d$xrow %in% avg$T] <- NA
	d1d$rP2O5c[d1d$xrow %in% avg$U] <- NA
	d1d$rK2Oc[d1d$xrow %in% avg$V] <- NA
	d1d$gm_fresh[d1d$xrow %in% avg$AE] <- NA
	d1d$gm_dmc[d1d$xrow %in% avg$AF] <- NA
	d1d$gm_Nc[d1d$xrow %in% avg$AG] <- NA
	d1d$gm_P2O5c[d1d$xrow %in% avg$AH] <- NA
	# contents on a dry matter basis (mg/g DM), elemental P and K
	d1d$yield_N <- d1d$Nc / (d1d$yield_dm_content / 100)
	d1d$yield_P <- d1d$P2O5c / 2.29 / (d1d$yield_dm_content / 100)
	d1d$yield_K <- d1d$K2Oc / 1.2051 / (d1d$yield_dm_content / 100)
	d1d$dmy_residue <- d1d$fwy_residue * d1d$residue_dm_content / 100
	d1d$residue_N <- d1d$rNc / (d1d$residue_dm_content / 100)
	d1d$residue_P <- d1d$rP2O5c / 2.29 / (d1d$residue_dm_content / 100)
	d1d$residue_K <- d1d$rK2Oc / 1.2051 / (d1d$residue_dm_content / 100)

	crops <- data.frame(
		crop_nl = c("Aardappel", "Waspeen", "Peen", "Suikerbiet", "Snijmaïs", "Korrelmais", "Triticale", "Conservenerwt", "Stamslaboon", "Zomergerst", "Broccoli", "Luzerne", "Grasklaver", "Astilbe", "Prei", "Boshaag jr1", "Boshaag jr2"),
		crop = c("potato", "carrot", "carrot", "sugar beet", "maize", "maize", "triticale", "pea", "green bean", "barley", "broccoli", "lucerne", "rye grass", "astilbe", "leek", "tree nursery", "tree nursery"),
		yield_part = c("tubers", "roots", "roots", "roots", "aboveground biomass", "grain", "grain", "seed", "pod", "grain", "flowers", "aboveground biomass", "aboveground biomass", "rhizome", "leaves", "stems", "stems")
	)
	# "Waspeen" is washed carrot, "Peen" carrot; "Conservenerwt" processing pea; "Stamslaboon" dwarf French bean; "Boshaag" forest and hedge nursery plants (year 1 and 2)
	d1d <- merge(d1d, crops, by="crop_nl", all.x=TRUE)
	d1d$intercrops <- ifelse(d1d$crop_nl == "Grasklaver", "white clover", NA)       # grass-clover sown as a mixture
	d1d$intercrop_type <- ifelse(d1d$crop_nl == "Grasklaver", "mixed", NA)
	d1d$grain_moisture[!d1d$crop %in% c("barley", "triticale")] <- NA   # "vocht%" of maize is its DM content (equals column N)
	d1d$yield_moisture <- 100 - d1d$yield_dm_content                     # gross fresh yield: moisture of the fresh product
	d1d$yield_isfresh <- ifelse(is.na(d1d$yield_moisture), NA, TRUE)
	# paper 2.2.2.1: marketable yield of spring barley is at 15% moisture; of silage maize and lucerne in kg DM/ha
	# (grass-clover likewise: marketable = fresh x DM); those go to yield_dry
	forage <- d1d$yield_part == "aboveground biomass"
	d1d$yield_dry <- ifelse(forage, d1d$yield_marketable, NA)
	d1d$yield_marketable[forage] <- NA
	# main product contents as tuber_* (potato), grain_* (cereals, pea), leaf_* (leek) and root_N/root_K (carrot, sugar beet) where terminag has them
	tuber <- d1d$crop == "potato"
	grain <- d1d$yield_part %in% c("grain", "seed")
	leaf <- d1d$yield_part %in% "leaves"
	root <- d1d$yield_part %in% "roots"
	d1d$leaf_N <- ifelse(leaf, d1d$yield_N, NA)
	d1d$leaf_P <- ifelse(leaf, d1d$yield_P, NA)
	d1d$leaf_K <- ifelse(leaf, d1d$yield_K, NA)
	d1d$root_N <- ifelse(root, d1d$yield_N, NA)
	d1d$root_K <- ifelse(root, d1d$yield_K, NA)
	d1d[leaf, c("yield_N", "yield_P", "yield_K")] <- NA
	d1d[root, c("yield_N", "yield_K")] <- NA                          # no root_P in terminag: root P stays in yield_P
	d1d$tuber_N <- ifelse(tuber, d1d$yield_N, NA)
	d1d$tuber_P <- ifelse(tuber, d1d$yield_P, NA)
	d1d$tuber_K <- ifelse(tuber, d1d$yield_K, NA)
	d1d$grain_N <- ifelse(grain, d1d$yield_N, NA)
	d1d$grain_P <- ifelse(grain, d1d$yield_P, NA)
	d1d$grain_K <- ifelse(grain, d1d$yield_K, NA)
	d1d[tuber | grain, c("yield_N", "yield_P", "yield_K")] <- NA
	d1d$plot_id <- ifelse(d1d$compost, paste0(d1d$field, "-compost"), d1d$field)
	d1d$cover_crop <- d1d$gm

## d1dgm from r1d: green manure crops measured after the main crop (own records)
	gmr <- !d1d$compost & !is.na(d1d$gm_fresh)    # compost-plot green manure values repeat those of the main plot
	d1dgm <- data.frame(
		year = d1d$year[gmr],
		field = d1d$field[gmr],
		plot_id = d1d$plot_id[gmr],
		gm = d1d$gm[gmr],
		previous_crop = d1d$crop[gmr],
		fwy_total = d1d$gm_fresh[gmr],
		dmy_total = d1d$gm_fresh[gmr] * d1d$gm_dmc[gmr],
		crop_N = d1d$gm_fresh[gmr] * d1d$gm_Nc[gmr] / 1000,
		crop_P = d1d$gm_fresh[gmr] * d1d$gm_P2O5c[gmr] / 2.29 / 1000,
		crop_K = d1d$gm_fresh[gmr] * d1d$gm_K2Oc[gmr] / 1.2051 / 1000,
		residue_removed = d1d$gm_removed[gmr]       # green manure harvested and removed
	)
	gmcrops <- c("Klaver"="clover", "Triticale"="triticale", "Zomergerst"="barley", "Zomergerst erwt mengsel"="barley", "Luzerne"="lucerne", "Japanse haver"="black oats", "Gras-klaver"="rye grass", "Grasklaver"="rye grass")
	gmint <- c("Zomergerst erwt mengsel"="pea", "Gras-klaver"="white clover", "Grasklaver"="white clover")
	# "Japanse haver" is Avena strigosa; grass-clover is English ryegrass + white clover (paper 2.1.3.3); mixtures measured as a whole
	d1dgm$crop <- gmcrops[d1dgm$gm]
	d1dgm$intercrops <- gmint[d1dgm$gm]
	d1dgm$intercrop_type <- ifelse(is.na(d1dgm$intercrops), NA, "mixed")
	d1dgm$yield_part <- "none"
	d1dgm$yield <- NA                                # green manure not harvested for yield
	d1dgm$yield_moisture <- NA
	d1dgm$yield_isfresh <- NA
	d1d$cover_crop <- ifelse(is.na(gmint[d1d$gm]), gmcrops[d1d$gm], paste(gmcrops[d1d$gm], gmint[d1d$gm], sep=";"))

## dates from paper Appendix 4; assumed dates (italic in the paper) left NA
	# typos corrected: 2009 green manure sown "15-aug-10" (2009), 2013 34.1 harvest "2-aug-15" (2013), 2016 33.1 sown "26-mei-15" (2016)
	dates <- read.csv(header=TRUE, na.strings="", text="
year,f4,crop2,planting_date,emergence_date,harvest_date,gm_sow,gm_inc
2000,32.1,,2000-05-30,2000-06-07,2000-10-20,,
2000,32.2,,2000-04-18,,2000-09-27,,
2000,33.1,,2000-04-28,2000-05-10,2000-09-21,2000-06-16,2000-12-21
2000,33.2,,1999-10-25,1999-11-02,2000-07-21,2000-09-12,2000-12-21
2000,34.1,pea,2000-03-21,2000-04-11,2000-06-16,2000-10-17,2000-12-21
2000,34.1,green bean,2000-06-27,,,,
2000,34.2,,2000-04-20,2000-05-12,2000-07-27,2000-09-12,2000-12-21
2001,32.1,pea,2001-04-04,2001-05-01,2001-06-27,,
2001,32.1,green bean,2001-07-05,,2001-09-14,,
2001,32.2,,2001-05-02,,2001-10-20,,
2001,33.1,,2001-06-07,,,,
2001,33.2,,2001-04-05,,2001-08-28,,
2001,34.1,,2001-04-18,,2001-09-24,,
2001,34.2,,2001-03-06,,2001-07-25,,
2002,32.1,,2002-04-15,,2002-09-17,,
2002,32.2,,2002-04-03,,2002-08-02,,
2002,33.1,pea,2002-03-16,,2002-06-25,2002-09-09,
2002,33.1,green bean,2002-07-02,,,,
2002,33.2,,2002-03-27,,2002-07-27,2002-09-09,2002-11-06
2002,34.1,,2002-04-23,,2002-10-31,,
2002,34.2,,2002-05-30,,2002-12-18,,
2003,32.1,,2003-04-30,,2003-10-16,,
2003,32.2,,2003-03-21,,2003-07-15,2003-08-26,
2003,33.1,,2003-04-23,,2003-09-16,2003-09-30,
2003,33.2,,2003-05-27,2003-06-03,2003-12-11,,
2003,34.1,,2003-04-04,,2003-06-30,2003-08-26,
2003,34.2,pea,2003-03-18,,2003-06-19,2003-09-30,
2003,34.2,green bean,2003-06-30,,2003-09-08,,
2004,32.1,,2004-04-13,2004-05-10,2004-07-19,,
2004,32.2,,2004-05-19,2004-06-01,,,
2004,33.1,,2004-05-19,2004-06-01,,,
2004,33.2,,2004-04-14,2004-04-22,2004-07-29,,
2004,34.1,,2004-04-14,2004-04-22,2004-07-29,,
2004,34.2,,2004-04-14,,2004-09-20,,
2005,32.1,,2005-06-29,,2005-09-19,2005-09-24,
2005,32.2,,2005-04-05,,2005-09-15,,
2005,33.1,,2005-03-23,2005-04-04,2005-07-19,2005-08-17,
2005,33.2,,2005-04-15,,2007-02-07,,
2005,34.1,,2005-04-21,2005-05-02,2006-06-02,,
2005,34.2,,2005-03-23,2005-05-02,2005-08-02,2005-08-09,
2006,32.1,,2006-03-24,2006-04-04,2006-07-21,2006-09-21,
2006,32.2,,2006-04-22,2006-05-03,,,
2006,33.1,,2006-04-06,2006-05-11,2006-08-08,,
2006,33.2,,2005-04-15,,2007-02-07,,
2006,34.1,,2006-07-07,,2006-11-27,,
2006,34.2,,2005-08-15,,2006-10-16,,
2007,32.1,,2007-04-23,,2008-11-26,,
2007,32.2,,2007-04-02,,2007-07-16,,
2007,33.1,,2006-08-18,,2008-05-27,,
2007,33.2,,2007-03-28,2007-05-01,2007-07-04,,
2007,34.1,,2007-07-06,,2007-11-13,,
2007,34.2,,2007-06-28,,2007-12-11,,
2008,32.1,,2007-04-23,,2008-11-26,,
2008,32.2,,2008-04-11,2008-05-05,2008-08-08,,
2008,33.1,,2008-06-12,,2008-12-10,,
2008,33.2,,,,2008-10-31,,
2008,34.1,,2008-05-06,,2008-08-07,2008-08-11,2009-03-14
2008,34.2,,2008-04-22,2008-05-05,2008-10-10,2008-10-24,
2009,32.1,,2009-04-02,2009-04-29,2009-08-01,,
2009,32.2,,2008-08-11,,,,
2009,33.1,,2009-04-25,2009-05-08,2009-10-10,,
2009,33.2,,2009-06-15,,2009-12-10,,
2009,34.1,,2009-03-19,2009-04-04,2009-08-01,,
2009,34.2,,2009-04-10,,2009-08-07,,
2010,32.1,,2009-08-18,,,,
2010,32.2,,2010-06-24,,2010-11-01,,
2010,33.1,,2010-05-14,,2010-09-14,,
2010,33.2,,2010-05-08,,2010-10-14,,
2010,34.1,,2010-04-02,,2010-09-01,,
2010,34.2,,2010-03-25,,2010-08-10,,
2011,32.1,,2011-06-22,,2011-10-24,,
2011,32.2,,2011-03-22,,2011-08-01,2011-09-01,2011-12-12
2011,33.1,,2011-05-02,,2011-09-30,,2012-03-20
2011,33.2,,2011-05-25,2011-06-03,2011-11-29,,
2011,34.1,,2011-04-09,2011-04-21,2011-06-28,2011-07-14,2012-06-05
2011,34.2,,2011-03-30,2011-04-27,2011-07-12,2011-09-01,2011-12-12
2012,32.1,,2012-03-15,2012-03-29,2012-07-24,2012-08-15,2012-12-05
2012,32.2,,2012-05-23,2012-06-01,2012-11-19,,
2012,33.1,,2012-03-23,2012-05-05,2012-07-26,2012-08-10,2013-03-07
2012,33.2,,2012-05-07,2012-05-17,2012-09-29,2012-10-09,2013-03-22
2012,34.1,,2012-06-27,,2012-11-01,,
2012,34.2,,2012-03-16,2012-04-04,2012-06-22,2012-06-29,2013-06-07
2013,32.1,,2013-05-23,2013-06-01,2013-11-01,,
2013,32.2,,2013-05-08,2013-05-29,2013-10-16,2013-10-22,2014-03-11
2013,33.1,,2013-04-01,2013-04-24,2013-06-28,2013-07-31,2014-05-26
2013,33.2,,2013-04-10,2013-05-12,2013-08-28,2013-09-04,2014-02-19
2013,34.1,,2013-04-04,2013-04-20,2013-08-02,2013-09-04,2014-02-19
2013,34.2,,2013-06-28,,2013-11-27,,
2014,32.1,,2014-05-02,2014-05-18,2014-10-02,2014-10-13,2015-03-12
2014,32.2,,2014-03-28,2014-04-26,2014-08-11,2014-08-25,2015-03-12
2014,33.1,,2014-06-26,,2014-11-14,,
2014,33.2,,2014-03-21,2014-04-05,2014-06-20,2014-07-18,2015-05-19
2014,34.1,,2014-05-21,2014-06-01,2014-10-09,2014-10-20,2015-04-20
2014,34.2,,2014-03-17,2014-04-20,2014-07-26,2014-08-25,2015-04-20
2015,32.1,,2015-04-11,2015-05-08,2015-08-25,2015-08-28,2016-03-15
2015,32.2,,2015-04-16,2015-04-29,2015-07-09,2015-07-30,2016-05-17
2015,33.1,,2015-03-24,2015-04-10,2015-08-01,2015-08-28,2016-03-11
2015,33.2,,2015-06-25,,2015-11-16,,
2015,34.1,,2015-05-05,2015-05-16,2015-10-12,2015-10-15,
2015,34.2,,2015-05-29,2015-06-08,2015-11-16,,
2016,32.1,,2016-03-22,2016-04-08,2016-06-13,2016-07-15,
2016,32.2,,2016-07-08,,2016-11-01,,
2016,33.1,,2016-05-26,2016-06-19,2016-11-24,,
2016,33.2,,2016-03-21,2016-04-05,2016-07-25,2016-08-24,2016-11-29
2016,34.1,,2016-04-08,2016-05-06,2016-08-05,2016-08-24,2016-11-29
2016,34.2,,2016-05-04,2016-05-11,2016-09-20,,
")
	dates$year <- as.character(dates$year)
	dates$f4 <- sprintf("%.1f", dates$f4)
	dates$crop2[is.na(dates$crop2)] <- ""
	gmdates <- unique(dates[!is.na(dates$gm_sow) | !is.na(dates$gm_inc), c("year", "f4", "gm_sow", "gm_inc")])
	names(gmdates)[3:4] <- c("planting_date", "land_prep_date")      # "inwerk" date: green manure worked into the soil (tillage)

## d1e from r1e: soil fertility (Nov., 0-30 cm, after harvest) and soil mineral N per field and year
	g1e <- r1e[r1e[[1]] %in% "BIO", ]
	d1e <- data.frame(
		year = g1e[[2]],
		field = g1e[[3]],
		soil_SOM = as.numeric(g1e[[14]]),                     # loss on ignition
		soil_SOM_NIRS = as.numeric(g1e[[15]]),                # NIRS
		soil_N_total = as.numeric(g1e[[17]]),                 # mg/kg (NIRS)
		soil_C_total = as.numeric(g1e[[20]]) / 10,            # g/kg -> %
		soil_P_Pw = as.numeric(g1e[[21]]),                    # Pw (water extractable), mg P2O5/L soil; "Pw berekend" not used
		soil_K =as.numeric(g1e[[27]]),                       # K-CaCl2 (PAE), mg K/kg
		soil_K_exch = as.numeric(g1e[[28]]) / 10,             # K soil stock (on CEC), mmol+/kg -> cmol(+)/kg
		soil_K_index = as.numeric(g1e[[29]]),                 # K-getal
		soil_CEC = as.numeric(g1e[[30]]) / 10,                # mmol+/kg -> cmol(+)/kg
		soil_BS = as.numeric(g1e[[31]]),                      # CEC occupation, %
		soil_Ca_exch = as.numeric(g1e[[30]]) / 10 * as.numeric(g1e[[32]]) / 100,   # CEC x Ca occupation
		soil_Mg_exch = as.numeric(g1e[[30]]) / 10 * as.numeric(g1e[[33]]) / 100,
		soil_Na_exch = as.numeric(g1e[[30]]) / 10 * as.numeric(g1e[[35]]) / 100,
		soil_pH_KCl = as.numeric(g1e[[36]]),
		soil_S_total = as.numeric(g1e[[37]]),                 # mg S/kg
		soil_Mg = as.numeric(g1e[[40]]),                      # Mg-CaCl2, mg/kg
		soil_Na = as.numeric(g1e[[41]]),                      # Na-CaCl2, mg/kg
		soil_B = as.numeric(g1e[[42]]),                       # labelled ug/kg; 2004 values (0.27-0.43) are mg/kg, later ones (111-364) ug/kg
		soil_clay = as.numeric(g1e[[47]]),                    # "lutum" (< 2 um), %
		soil_silt = as.numeric(g1e[[48]]),
		soil_sand = as.numeric(g1e[[49]])
	)
	d1e$soil_B <- ifelse(d1e$soil_B > 1, d1e$soil_B / 1000, d1e$soil_B)   # ug/kg -> mg/kg
	# soil P (CaCl2 and P-AL) is in the long table (d1eP)

## d1elong from r1e: soil mineral N (NO3 + NH4) per layer and sampling time
	nm <- list(c(6, 0, 30, "spring"), c(8, 0, 30, "after harvest"), c(9, 30, 60, "after harvest"), c(11, 0, 30, "November"), c(12, 30, 60, "November"), c(13, 60, 90, "November"))
	d1elong <- do.call(rbind, lapply(nm, function(x) data.frame(
		year = g1e[[2]],
		field = g1e[[3]],
		soil_sampling = x[4],
		depth_top = as.numeric(x[2]),
		depth_bottom = as.numeric(x[3]),
		soil_N_min_total = as.numeric(g1e[[as.integer(x[1])]])   # kg N/ha
	)))
	d1elong <- d1elong[!is.na(d1elong$soil_N_min_total), ]

## d1flong from r1f: nematodes per 100 ml soil (columns E-AC) and cysts per 500 ml soil (AE-AH)
	g1f <- r1f[r1f[[1]] %in% "BIO", ]
	nema <- c("Meloidogyne spp.", "Meloidogyne chitwoodi", "Meloidogyne fallax", "Meloidogyne hapla", "Meloidogyne naasi", "Pratylenchus spp.", "Pratylenchus penetrans", "Pratylenchus crenatus", "Pratylenchus neglectus", "Pratylenchus vulnus", "Trichodoridae", "Paratrichodorus spp.", "Paratrichodorus pachydermus", "Paratrichodorus teres", "Paratrichodorus anemonus", "Trichodorus similis", "Trichodorus primitivus", "Trichodorus cylindricus", "Trichodorus sparsus", "Paratylenchus spp.", "Rotylenchus spp.", "Tylenchorhynchus spp.", "Helicotylenchus spp.", "Hemicycliophora spp.", "saprophytic nematodes", "Heterodera spp. (J2)")
	d1flong <- data.frame(
		year = rep(g1f[[2]], length(nema)),
		field = rep(g1f[[3]], length(nema)),
		pest_species = rep(nema, each=nrow(g1f)),
		pest_incidence = as.numeric(unlist(g1f[, 5:30]))   # number per 100 ml soil (J2 juveniles of Heterodera: unit not stated)
	)
	d1fcyst <- data.frame(
		year = rep(g1f[[2]], 2),
		field = rep(g1f[[3]], 2),
		pest_species = rep(c("Globodera spp.", "Heterodera spp."), each=nrow(g1f)),
		cyst_count = as.numeric(c(g1f[[31]], g1f[[33]])),            # cysts per 500 ml soil
		cyst_juveniles = as.numeric(c(g1f[[32]], g1f[[34]]))         # live juveniles in the cysts
	)
	d1flong <- merge(d1flong, d1fcyst, by=c("year", "field", "pest_species"), all=TRUE)
	d1flong <- d1flong[!(is.na(d1flong$pest_incidence) & is.na(d1flong$cyst_count) & is.na(d1flong$cyst_juveniles)), ]

## d1glong from r1g: organic manure applications (3 per field and year: gift 1, gift 2, compost)
	g1g <- r1g[r1g[[1]] %in% c("BIO", "BIOcompost"), ]
	om <- list(6:15, 21:30, 36:45)
	d1glong <- do.call(rbind, lapply(1:3, function(i) data.frame(
		compost = g1g[[1]] == "BIOcompost",
		year = g1g[[2]],
		field = g1g[[3]],
		crop_nl = g1g[[4]],
		order = i,
		OM_type = g1g[[om[[i]][1]]],
		OM_amount = as.numeric(g1g[[om[[i]][2]]]) * 1000,       # m3/ha (slurry, vinasse) or t/ha (solid manure, compost) -> kg/ha, 1 m3 taken as 1 t
		month = g1g[[om[[i]][3]]],
		fertilization_method = g1g[[om[[i]][4]]],
		OM_N = as.numeric(g1g[[om[[i]][5]]]),                   # total N, kg/m3 or kg/t
		OM_NH4 = as.numeric(g1g[[om[[i]][6]]]),                 # mineral N, kg/m3 or kg/t
		OM_P = as.numeric(g1g[[om[[i]][8]]]) / 2.29,            # kg P2O5 -> kg P per m3 or t
		OM_K = as.numeric(g1g[[om[[i]][9]]]) / 1.2051,          # kg K2O -> kg K per m3 or t
		OM_OM = as.numeric(g1g[[om[[i]][10]]])                  # organic matter, kg/m3 or kg/t
	)))
	d1glong <- d1glong[!is.na(d1glong$OM_type), ]
	d1glong$OM_type <- c(RDM="liquid manure", VRM="farmyard manure", VK="vinasse", compost="compost")[d1glong$OM_type]   # cattle slurry, solid cattle manure, vinasse potash
	d1glong$fertilization_method <- c("BI"="injection", "BI rij"="row injection", "SK"="slit injection", "SS"="broadcast (manure spreader)")[d1glong$fertilization_method]
	# months "6+8", "8+10", "7/8" are two applications; month "0.03" (2007, 33.2b) is not interpretable and left NA
	mm <- strsplit(ifelse(d1glong$month == "0.03", NA, d1glong$month), "[+/]")
	d1glong$OM_date <- sapply(seq_along(mm), function(i) if (is.na(mm[[i]][1])) NA else paste(sprintf("%s-%02d", d1glong$year[i], as.integer(mm[[i]])), collapse=";"))
	d1glong$month <- NULL

	# totals per field and year (amount x content)
	om_key <- d1glong[, c("compost", "year", "field")]
	d1g <- aggregate(data.frame(
		N_organic = d1glong$OM_amount / 1000 * d1glong$OM_N,
		P_organic = d1glong$OM_amount / 1000 * d1glong$OM_P,
		K_organic = d1glong$OM_amount / 1000 * d1glong$OM_K,
		compost_amount = ifelse(d1glong$OM_type == "compost", d1glong$OM_amount, 0)
	), om_key, sum)
	d1g$OM_used <- TRUE
	d1gm <- data.frame(
		compost = g1g[[1]] == "BIOcompost",
		year = g1g[[2]],
		field = g1g[[3]],
		N_fertilizer = as.numeric(g1g[[59]]),        # BG: mineral fertilizer N total (0: no mineral fertilizer used)
		P_fertilizer = as.numeric(g1g[[60]]),
		K_fertilizer = as.numeric(g1g[[61]])
	)
	d1g <- merge(d1gm, d1g, by=c("compost", "year", "field"), all.x=TRUE)
	d1g$OM_used[is.na(d1g$OM_used)] <- FALSE
	d1g[!d1g$OM_used, c("N_organic", "P_organic", "K_organic", "compost_amount")] <- 0

## d1i from r1i1 and r1i2: groundwater nitrate (tubes of 2.5 m, filter zone ~2 m below surface)
	dt1 <- as.character(as.Date(as.numeric(names(r1i1)[-(1:3)]), origin="1899-12-30"))
	d1i1 <- data.frame(
		field = rep(r1i1$Perceel, length(dt1)),
		sampling_point = rep(paste(r1i1$Perceel, r1i1$Meetpunt, sep="-"), length(dt1)),
		date = rep(dt1, each=nrow(r1i1)),
		water_NO3 = as.numeric(unlist(r1i1[, -(1:3)])) * 62 / 14      # mg NO3-N/L -> mg NO3/L
	)
	dt2 <- as.character(as.Date(as.numeric(names(r1i2)[-(1:4)]), origin="1899-12-30"))
	d1i2 <- data.frame(
		f4 = rep(r1i2[["Perceel!"]], length(dt2)),
		sampling_point = rep(paste(r1i2[["Perceel!"]], r1i2[["meting!"]], sep="-"), length(dt2)),   # 8 points per field (both halves), 3 used from 2005
		date = rep(dt2, each=nrow(r1i2)),
		water_NO3 = as.numeric(unlist(r1i2[, -(1:4)])) * 62 / 14
	)
	d1i2$field <- c("32.1"="32.1b", "32.2"="32.2a", "33.1"="33.1a", "33.2"="33.2b", "34.1"="34.1a", "34.2"="34.2b")[sprintf("%.1f", as.numeric(d1i2$f4))]
	d1i2$f4 <- NULL
	d1i <- rbind(d1i1, d1i2)
	d1i <- d1i[!is.na(d1i$water_NO3), ]
	d1i$water_sample_type <- "groundwater"
	d1i$water_sample_depth <- 2                     # paper 2.2.6: "ca. 2 m"

## d1j from r1j: irrigation per field and year
	g1j <- r1j[r1j[[1]] %in% c("BIO", "BIOcompost"), ]
	d1j <- data.frame(
		compost = g1j[[1]] == "BIOcompost",
		year = g1j[[2]],
		field = g1j[[3]],
		irrigation_amount = as.numeric(g1j[[6]])      # F: "beregening", mm
	)
	d1j$irrigated <- d1j$irrigation_amount > 0

## d1k from r1k: groundwater depth per tube and date
	dt3 <- as.character(as.Date(as.numeric(names(r1k)[-(1:2)]), origin="1899-12-30"))
	d1k <- data.frame(
		field = rep(r1k$perceel, length(dt3)),
		sampling_point = rep(paste0("tube ", r1k[["buisnr."]]), length(dt3)),
		date = rep(dt3, each=nrow(r1k)),
		groundwater_depth = as.numeric(unlist(r1k[, -(1:2)])) / 100     # cm below surface -> m
	)

## build d
	d1d <- merge(d1d, d1g, by=c("compost", "year", "field"), all.x=TRUE)
	d1d <- merge(d1d, d1j, by=c("compost", "year", "field"), all.x=TRUE)
	# soil was sampled in the main plots only (paper 2.2.11)
	d1d <- merge(d1d, data.frame(compost=FALSE, d1e), by=c("compost", "year", "field"), all.x=TRUE)
	d1d$f4 <- substr(d1d$field, 1, 4)
	d1d$crop2 <- ifelse(d1d$year < "2004" & d1d$crop %in% c("pea", "green bean"), d1d$crop, "")
	d1d <- merge(d1d, dates[, c("year", "f4", "crop2", "planting_date", "emergence_date", "harvest_date")], by=c("year", "f4", "crop2"), all.x=TRUE)
	# pea/bean double crops: one manure record per field and year, applied before the pea
	bean <- d1d$crop2 == "green bean"
	d1d[bean, c("N_organic", "P_organic", "K_organic")] <- NA
	d1d$OM_used[bean] <- NA
	# soil was sampled in November, after the bean
	d1d[d1d$crop2 == "pea", setdiff(names(d1e), c("year", "field"))] <- NA

	d1dgm$f4 <- substr(d1dgm$field, 1, 4)
	d1dgm <- merge(d1dgm, gmdates, by=c("year", "f4"), all.x=TRUE)

	d1d$rec <- "main crop"
	d1dgm$rec <- "green manure"
	d1dgm$compost <- FALSE
	d1dgm$compost_amount <- 0                       # compost only on the compost plots (and 32.1b in 2007)
	d <- carobiner::bindr(d1d, d1dgm)
	d$trial_id <- paste(d$field, d$year, sep="_")
	d$treatment <- ifelse(d$compost, "compost", "farm system")
	d$compost <- NULL

	# previous crop: last main crop on the same field in the previous year
	pc <- d1d[!d1d$compost, c("field", "year", "crop", "crop2")]
	pc <- pc[pc$crop2 != "pea", ]
	pc$year <- as.character(as.integer(pc$year) + 1)
	names(pc)[3] <- "pcrop"
	d <- merge(d, pc[, 1:3], by=c("field", "year"), all.x=TRUE)
	main <- d$rec == "main crop"
	d$previous_crop[main] <- d$pcrop[main]
	d$previous_crop[main & d$crop2 == "green bean"] <- "pea"
	d$pcrop <- NULL

	d$country <- "Netherlands"
	d$adm1 <- "Limburg"
	d$adm2 <- "Venray"
	d$location <- "Vredepeel"
	d$site <- "WUR trial site Vredepeel, organic system"
	# Vredeweg (5816 AJ), address of the trial site (OpenStreetMap); site ~170 ha
	d$longitude <- 5.8525
	d$latitude <- 51.5478
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 1000
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$land_prep_method <- "ploughing"            # data from the ploughed half of each field

	d <- d[order(d$year, d$field, d$plot_id, d$rec == "green manure", d$crop2 != "pea"), ]
	d$plot_id <- paste(d$plot_id, d$year, sep="_")

	# drop records without any measurement; compost plots 2011-2012 and 34.1a 2013 are kept for their compost history
	meas <- c("yield", "yield_marketable", "yield_dry", "fwy_residue", "fwy_total", "soil_SOM", "soil_SOM_NIRS", "soil_P_Pw")
	d <- d[rowSums(!is.na(d[, meas])) > 0 | d$compost_amount %in% 1:1e6, ]
	d$record_id <- seq_len(nrow(d))
	d <- d[, !names(d) %in% c("rec", "xrow", "field", "year", "crop_nl", "f4", "crop2", "gm", "yield_dm_content", "residue_dm_content", "Nc", "P2O5c", "K2Oc", "rNc", "rP2O5c", "rK2Oc", "gm_fresh", "gm_dmc", "gm_Nc", "gm_P2O5c", "gm_K2Oc", "gm_removed")]

## long table: soil mineral N, nematodes, manure applications, groundwater; linked by trial_id and plot_id
	d1glong$plot_id <- ifelse(d1glong$compost, paste0(d1glong$field, "-compost"), d1glong$field)
	d1glong$compost <- NULL
	d1glong$crop_nl <- NULL
	# winter samples (Nov-Mar) belong to the preceding growing season
	d1i$year <- substr(d1i$date, 1, 4)
	d1i$year <- ifelse(substr(d1i$date, 6, 7) < "08", as.character(as.integer(d1i$year) - 1), d1i$year)
	d1k$year <- substr(d1k$date, 1, 4)
	d1k$year <- ifelse(substr(d1k$date, 6, 7) < "08", as.character(as.integer(d1k$year) - 1), d1k$year)
	# soil P by two methods (CaCl2 and P-AL, ammonium lactate), Nov., 0-30 cm: in the long table, one row per method
	# (a variable cannot be in both the wide and the long table)
	d1eP <- data.frame(
		year = rep(g1e[[2]], 2),
		field = rep(g1e[[3]], 2),
		soil_sampling = "November",
		depth_top = 0,
		depth_bottom = 30,
		soil_P = c(as.numeric(g1e[[24]]),                    # P-CaCl2 (PAE) measured with Pw, mg P/kg (used in paper)
			as.numeric(g1e[[26]]) * 10 / 2.29),              # P-AL, mg P2O5/100 g -> mg P/kg
		soil_P_method = rep(c("CaCl2", "ammonium lactate"), each=nrow(g1e))
	)
	d1eP <- d1eP[!is.na(d1eP$soil_P), ]
	dlong <- carobiner::bindr(d1elong, d1eP, d1flong, d1i, d1k)
	dlong$plot_id <- dlong$field
	dlong <- carobiner::bindr(dlong, d1glong)
	dlong$trial_id <- paste(dlong$field, dlong$year, sep="_")
	dlong$plot_id <- paste(dlong$plot_id, dlong$year, sep="_")
	dlong$field <- NULL
	dlong$year <- NULL
	# keep only rows that link to a record in d
	dlong <- dlong[paste(dlong$trial_id, dlong$plot_id) %in% paste(d$trial_id, d$plot_id), ]

	carobiner::write_files(path, meta, d, long=dlong)
}
