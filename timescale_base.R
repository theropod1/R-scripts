##function straticol()
#' return a named vector of the standard stratigraphic color scheme
#' @param nam optional name or vector of names of stratigraphic intervals to return color values for
#' @return a named vector of stratigraphic colors, matching nam if supplied
#' @export straticol

straticol<-function(nam=NULL,defaultcol=NA){
	stratifill<-c('#FDEDEC','#FDEDEC','#FDECE4','#FDECE4','#FEECDB','#FEECDB','#FEEBD2','#FFF2D3','#FFF2C7','#FFF2C7','#FFF2BA','#FFEDB3','#FFF0B9','#FFEFAF','#F9F97F','#FFFFBF','#FFF2CD','#FFFFB3','#FFF2C3','#FFFF99','#FFFF73','#FFFF66','#FFEC8C','#FFFF59','#FFFF4D','#FFEC73','#FFFF41','#FFFF33','#FFEC55','#FFFF00','#FFE619','#FEE6AA','#FED99A','#FEC07A','#FDCDA1','#FDC091','#FDB482','#FCA773','#FDB46C','#FDBF6F','#FEBF65','#FDB462','#FDA75F','#FD9A52','#F2F91D','#F2FA8C','#E6F47F','#D9EF74','#CCE968','#BFE35D','#B3DE53','#A6D84A','#CCEA97','#BFE48A','#B3DF7F','#A6D975','#99D36A','#8CCD60','#8CCD57','#7FC64E','#D9F1F7','#CCECF4','#BFE7F1','#B3E3EE','#BFE7E5','#B3E2E3','#A6DDE0','#9AD9DD','#80CFD8','#99CEE3','#80C5DD','#67BCD8','#4EB3D3','#42AED0','#34B2C9','#E3B9DB','#D6AAD3','#C99BCB','#BD8CC3','#C983BF','#BC75B7','#B168B1','#B051A5','#A4469F','#983999','#812B92','#67C5CA','#FCC0B2','#FCB4A2','#FBA794','#FB9A85','#FB8D76','#FB8069','#FB745C','#E38776','#E37B68','#E36F5C','#E36350','#EF5845','#F04028','#CCD4C7','#BFD0C5','#BFD0BA','#B3CBB9','#A6C7B7','#99C2B5','#8CBEB4','#7EBCC6','#BFC26B','#B3BE6C','#A6B96C','#99B46C','#8CB06C','#80AB6C','#678F66','#67A599','#F2EDB3','#F2EDAD','#F1E19D','#F1E185','#F1D576','#F1C868','#E5D075','#E5C468','#E5B75A','#E5AC4D','#CB8C37','#E6F5E1','#D9F0DF','#CCECDD','#BFE6CF','#CCEBD1','#BFE6C3','#B3E1C2','#BFE6CF','#B3E1C2','#A6DCB5','#99D7B3','#B3E1B6','#A6DBAB','#99D69F','#8CD094','#7FCA93','#74C69C','#66C092','#4DB47E','#41B087','#33A97E','#1A9D6F','#009270','#E6F5C9','#D9F0BB','#CCEBAE','#B3E095','#CCDFAA','#BFD99D','#B3D492','#A6CF86','#B3CA8E','#A6C583','#99C078','#A6BA80','#99B575','#8CB06C','#7FA056','#99C08D','#9AD9DD','#FED96A','#FECC5C','#FEBF4E','#FEB342','#FED99A','#FDCC8A','#FDC07A','#FDB462','#F875A7','#F76898','#F75B89','#F74F7C','#F74370','#F73563','#FAA7C8','#F99BC1','#F881B5','#F768A9','#F668B2','#F4449F','#E61D8C','#DA037F','#F0047F','#AE027E','#F74370','#FDEDEC','#FEECDB','#FFF2D3','#FFF0B9','#FFF2CD','#FFF2C3','#FFEC8C','#FFEC55','#A6D84A','#8CCD57','#B3E3EE','#42AED0','#BD8CC3','#983999','#BFD0BA','#8CBEB4','#B3BE6C','#80AB6C','#F1E19D','#E5AC4D','#7FCA93','#1A9D6F')

	names(stratifill)<-c('Meghalayan','Upper Holocene','Northgrippian','Middle Holocene','Greenlandian','Lower Holocene','Holocene','Upper Pleistocene','Chibanian','Middle Pleistocene','Calabrian','Gelasian','Lower Pleistocene','Pleistocene','Quaternary','Piacenzian','Upper Pliocene','Zanclean','Lower Pliocene','Pliocene','Messinian','Tortonian','Upper Miocene','Serravallian','Langhian','Middle Miocene','Burdigalian','Aquitanian','Lower Miocene','Miocene','Neogene','Chattian','Rupelian','Oligocene','Priabonian','Bartonian','Lutetian','Ypresian','Eocene','Thanetian','Selandian','Danian','Paleocene','Paleogene','Cenozoic','Maastrichtian','Campanian','Santonian','Coniacian','Turonian','Cenomanian','Upper Cretaceous','Albian','Aptian','Barremian','Hauterivian','Valanginian','Berriasian','Lower Cretaceous','Cretaceous','Tithonian','Kimmeridgian','Oxfordian','Upper Jurassic','Callovian','Bathonian','Bajocian','Aalenian','Middle Jurassic','Toarcian','Pliensbachian','Sinemurian','Hettangian','Lower Jurassic','Jurassic','Rhaetian','Norian','Carnian','Upper Triassic','Ladinian','Anisian','Middle Triassic','Olenekian','Induan','Lower Triassic','Triassic','Mesozoic','Changhsingian','Wuchiapingian','Lopingian','Capitanian','Wordian','Roadian','Guadalupian','Kungurian','Artinskian','Sakmarian','Asselian','Cisuralian','Permian','Gzhelian','Kasimovian','Upper Pennsylvanian','Moscovian','Middle Pennsylvanian','Bashkirian','Lower Pennsylvanian','Pennsylvanian','Serpukhovian','Upper Mississippian','Visean','Middle Mississippian','Tournaisian','Lower Mississippian','Mississippian','Carboniferous','Famennian','Frasnian','Upper Devonian','Givetian','Eifelian','Middle Devonian','Emsian','Pragian','Lochkovian','Lower Devonian','Devonian','Pridoli','Ludfordian','Gorstian','Ludlow','Homerian','Sheinwoodian','Wenlock','Telychian','Aeronian','Rhuddanian','Llandovery','Silurian','Hirnantian','Katian','Sandbian','Upper Ordovician','Darriwilian','Dapingian','Middle Ordovician','Floian','Tremadocian','Lower Ordovician','Ordovician','Cambrian 10','Jiangshanian','Paibian','Furongian','Guzhangian','Drumian','Wuliuan','Miaolingian','Cambrian 4','Cambrian 3','Cambrian Series 2','Cambrian 2','Fortunian','Terreneuvian','Cambrian','Paleozoic','Phanerozoic','Ediacaran','Cryogenian','Tonian','Neoproterozoic','Stenian','Ectasian','Calymmian','Mesoproterozoic','Statherian','Orosirian','Rhyacian','Siderian','Paleoproterozoic','Proterozoic','unnamed1','Neoarchean','unnamed2','Mesoarchean','unnamed3','Paleoarchean','unnamed4','Eoarchean','Archean','Hadean','Precambrian','Late Holocene','Early Holocene','Late Pleistocene','Early Pleistocene','Late Pliocene','Early Pliocene','Late Miocene','Early Miocene','Late Cretaceous','Early Cretaceous','Late Jurassic','Early Jurassic','Late Triassic','Early Triassic','Late Pennsylvanian','Early Pennsylvanian','Late Mississippian','Early Mississippian','Late Devonian','Early Devonian','Late Ordovician','Early Ordovician')
	
	if(!is.null(nam) && any(nam%in%names(stratifill))){
	sf<-rep(defaultcol,length(nam))
	for(i in 1:length(sf)) if(nam[i] %in% names(stratifill)) sf[i]<-stratifill[which(names(stratifill)==nam[i])]
	names(sf)<-nam
	return(sf)
	}else{return(stratifill)}
}##



## class constructor for geotimescale
#' Create a custom geotimescale object
#'
#' @param data a matrix or data.frame, or a filename to read using read.csv(), containing a hierarchical stratigraphic table
#' @param bottom_name character string giving the name of the column containing the bottom age for each interval
#' @param top0 what value to use as top value for all intervals (defaults to 0, but can be set to small positive number if log-transformed plotting compatibility is desired)
#' @param append_cols optional named vector giving colors to use for plotting custom intervals. If names exactly match names in default stratigraphic table, colors of these intervals are overwritten by elements of append_cols.
#' @param na_col Color to add for plotting polygons of time intervals with no explicitly supplied color name in default stratigraphic color scheme and named append_cols elements
#' @return A 'geotimescale' object.
#' @export new_geotimescale

new_geotimescale <- function( data, bottom_name="bottom", top0=0,append_cols=character(), na_col="grey") {

 if(is.character(data) && length(data)==1 && file.exists(data)) read.csv(data) -> data
 
 data[order(data[,bottom_name]),]->data
 colnames(data)[which(colnames(data)!=bottom_name)]->CNAM
 
 unique(unlist(data[,CNAM]))->unique_intervals
 
  structure( data.frame( data[,which(colnames(data)!=bottom_name)], bottom=data[,bottom_name] ), class = c("geotimescale","data.frame") ) -> out
  colnames(out)<-c(CNAM,"bottom") #reorder columns
  #calculate top and mid of each row in geotimescale
  out$top<-c(top0, out$bottom)[1:length(out$bottom)]
  out$mid<-rowMeans(out[,c("bottom","top")])
  
  ##add stratigraphic colors
  stratifill<-straticol(unique_intervals,defaultcol=na_col) # get standard colors
  
  if(length(append_cols)>0 && !is.null(names(append_cols))){  # add custom colors
  if(any(names(append_cols)%in%names(stratifill))) stratifill[which(!names(stratifill)%in%names(append_cols))]->stratifill #overwrite existing entries in stratifill
  stratifill<-c(stratifill, append_cols) #append additional colors other than standard
  }
  
  #which(!(unique_intervals%in%names(stratifill)))->un_ind
  #if(length(un_ind)>0){rep(na_col,length(un_ind))->append_cols #add na colors
  #names(append_cols)<-unique_intervals[un_ind]
  #stratifill<-c(stratifill, append_cols) #append default color for intervals without specified fill
  #}
  
  attr(out,"stratifill")<-stratifill
  return(out)
}##



##timebin() function
#' timebin data based on numeric age data
#' @param x a vector of numeric age data
#' @param strat stratigraphic table
#' @param lower lower border of intervals
#' @param upper upper border of intervals
#' @param def_level default hierarchy level in strat to take interval names from (default 4, for stages in the phanerozoic dataframe)
#' @return either a single vector with binned time, or a two-column data.frame with the bottom and top ages for each time interval (if x is a character or factor)
#' @export timebin

timebin<-function(x,strat,lower=NULL,upper=NULL,def_level=4){
strat0<-strat
if(inherits(strat0,"geotimescale") | ("bottom"%in%colnames(strat0))  & ("top"%in%colnames(strat0))){
if(is.null(lower)) lower<-strat$bottom
if(is.null(upper)) upper<-strat$top
strat<-as.character(strat[,def_level])
}

if(is.numeric(x)){

y<-rep(NA,length(x))

for(i in 1:length(x)){
y_<-strat[lower>=x[i] & upper<=x[i]]

if(length(y_)==1) y_->y[i]
if(length(y_)>1) y_[1]->y[i]
if(length(y_)==0) NA->y[i]
}

}else if(is.character(x) | is.factor(x)){#XXX take named intervals and return matrix with bottom and top ages
y<-rep(NA,length(x))
cbind(y,y)->y
colnames(y)<-c("bottom","top")

if(inherits(strat0,"geotimescale") | ("bottom"%in%colnames(strat0))  & ("top"%in%colnames(strat0))){ strat0[,which(!colnames(strat0)%in%colnames(y))]->strat_names 
matrix(nrow=length(x),ncol=ncol(strat_names))->y_b->y_t
}else{
strat->strat_names
matrix(nrow=length(x),ncol=1)->y_b->y_t}


for(i in 1:length(x)){ #loop through x and find corresponding bottom and top values

if(inherits(strat0,"geotimescale") | ("bottom"%in%colnames(strat0))  & ("top"%in%colnames(strat0))){ 
for(j in 1:ncol(strat_names)){
which(strat_names[,j]==x[i])->xx
if(length(xx)>0){
max(lower[xx],na.rm=TRUE)->y_b[i,j]
min(upper[xx],na.rm=TRUE)->y_t[i,j]}
}

}else{
xx<-which(strat==x[i])
if(length(xx)>0){
max(lower[xx],na.rm=TRUE)->y_b[i,1]
min(upper[xx],na.rm=TRUE)->y_t[i,1]}
}

max(y_b[i,],na.rm=TRUE)->y[i,1]
min(y_t[i,],na.rm=TRUE)->y[i,2]
}
rownames(y)<-x

as.data.frame(y)->y
}

return(y)
}##



##divDyn_bin()
#' prepare an occurrence dataframe for analysis in divDyn, i.e. time-bin all occurrences based on mean age and assign them to a single numbered stage based on an ordered geotimescale object.
#' @param occ occurrence dataframe (e.g. from paleoDiv::pdb())
#' @param strat timescale to use for time-binning, e.g. phanerozoic (see below)
#' @param v verbosity setting (if TRUE, a list of all stages with their corresponding number is printed)
#' @param def_level level of stratigraphic table to use for binning, default 4 (stages)
#' @param na.rm remove NA values from bin
#' @ret what to return, can be "occurrences" for an occurrence dataset with additional columns for mean_ma (mean age), stg (stage, not necessarily international chronostratigraphy) and stg_n (numbered stage)

divDyn_bin<-function(occ=NULL,strat=NULL,agecols=c("lag","eag"),v=TRUE,def_level=4,ret="occurrences", na.rm=TRUE){
match.arg(ret,c("stratigraphy","timescale","occurrences"))->ret

if(is.null(strat) & exists("phanerozoic")) strat<-phanerozoic

STG_N<-seq_along(unique(strat[,def_level]))
names(STG_N)<-unique(strat[,def_level])
strat$stg_n<-STG_N[strat[,def_level]]

if(!is.null(occ)){
rowMeans(occ[,agecols])->occ$mean_ma
timebin(occ$mean_ma,strat,def_level=def_level)->occ$stg
occ$stg_n<-STG_N[occ$stg]

if(any(is.na(occ$stg_n))){
warning(paste0(sum(is.na(occ$stg_n))," NAs detected in time bin variable"))
if(na.rm==TRUE) occ<-occ[!is.na(occ$stg_n),]
}

if(v) print(STG_N)
if(ret=="occurrences") return(occ) else return(strat)}else{return(strat)}
}##


##goodsU() function
#' @param data data of one taxon whose coverage to estimate for each bin
#' @param bins name of column in data containing the binning variable, defaults to trying c("stg","stg_n","stage","bin") in that order
#' @param allbins vector containing all possible bins, useful for alignment for multiple taxa
#' @param taxa column containing the taxon variable, by default "tna","Species" and "identified_name" are all tried
#' @param ages optional character giving the age of each occurrence, for use in sorting the bins
#' @return a vector with the Good’s U (coverage indicator) for each bin as defined in data and bins
goodsU<-function(data, bins=c("stg","stg_n","stage","bin"), allbins=NULL, ages=NULL, tax=c("tna","Species","identified_name")){

if(length(tax)>1){#select from multiple entries for taxon column
which(tax%in%colnames(data))->tax_indices
if(length(tax_indices)==0) stop("No valid column containing tax variable found, please specify a valid column name as tax parameter!") else{ tax[tax_indices[1]]->tax
}}

if(length(bins)>1){#select from multiple entries for binning column
which(bins%in%colnames(data))->bins_indices
if(length(bins_indices)==0) stop("No valid column containing binning variable found, please specify a valid column name as bins parameter!") else{ bins[bins_indices[1]]->bins
}}

message("setting tax = ",tax,", bins = ",bins)

if(is.null(allbins)) allbins<-levels(factor(data[[bins]]))

coverage<-numeric(length(allbins))
names(coverage)<-allbins

for(i in allbins){

which(data[[bins]]==i)->indices
if(length(indices>0)){tmp2<-data[indices,]
table(tmp2[[tax]])->sptab
coverage[i]<-1-(sum(sptab==1)/nrow(tmp2))}else{coverage[i]<-0}
}

if(!is.null(ages)){ #sort by mean age or bin number
if(is.character(ages)) ages<-data[[ages]]
tapply(ages,factor(data[[bins]]),mean,na.rm=TRUE)->ages
coverage[rev(order(ages))]->coverage
}

return(coverage)
}##

##function apply_divDyn
#' apply the functions from divDyn (e.g. divDyn::divDyn or divDyn::subsample) across all occurrence dataframes in a list() object
#' @param occ list() object containing occurrence dataframes
#' @param subset_occ character vector or phylo-class object containing selection of entries in occ to use
#' @param strat stratigraphic table to use; should be an object of class geotimescale, or a data.frame conforming to the same structure with columns of stratigraphic hierarchy followed by bottom, top and mid for each interval. Alternatively can be a numeric vector of length 2 giving the starting age and bin width to be used to calculate diversity estimates for bins of uniform length without regard for stratigraphic boundaries. If NULL (default) phanerozoic as defined here is used, or c(4600,10) for ten-Ma bins starting at 650.123 Ma.
#' @param blocky Logical indicating whether rows in the output dataframe should be repeated to produce a "blocky" plotting dataframe using blockdiv(). Default FALSE, returns data.frame with single row per time bin
#' @param agecols character vector giving col names of lower and upper age for each occurrence (defaults to "lag" and "eag")
#' @param tax name of taxon column in each table in occ. Elements of occ that are not data.frames or matrices do not contain this and the agecols columns are automatically skipped.
#' @param def_level stratigraphic level to use for binning occurrences, defaults to 4 (for stages in phanerozoic)
#' @param minbin minimum number of time bins to run function, defaults to 3 (required for divDyn::divDyn)
#' @param stat statistic to retain from divDyn function, defaults to "divRT" for range-through diversity, can also be e.g. "divSIB" for sample in bin diversity   
#' @param unify_length logical indicating whether to return rows for all intervals in stat (if TRUE, the default) or to crop of bottom stages if no taxon has non-NA return values in them
#' @param FUN1 function to apply to each time-binned occurrence table in occ. Defaults to divDyn::divDyn, but can also be divDyn::subsample to perform a subsampling analysis on each dataset.
#' @param v verbosity setting
#' @param drop.insufficient Relevant when using shareholder quorum subsampling; Logical indicating whether to calculate good’s U as an indicator of coverage for each taxon and bin and set all entries in the results where U is lower than the chosen quorum (q parameter in ...) to NA. Note that this does not erase the effect of failed bins on divRT effects in sufficiently covered bins above or below then; in these cases, "divSIB" may be preferable if failed bins affect non-failed ones in an excessive manner.
#' @param ret character string giving setting for what to return; can be "diversity" (default, returns resulting diversity table), "occurrences" (returns occ with time-binned entries), "coverage" (returns coverage for each bin and taxon), or "timescale" (returns stratigraphic table used)
#' @param raw logical indicating whether to condense results into table or return raw output of FUN call in a list() (only applies if ret is "coverage" or "diversity"). Can be used in conjunction with output="list" or FUN=NULL to return raw subsampled datasets or raw divDyn tables before summarizing
#' @param na value to substitute for NA values
#' @param fill.na method for substituting NA values. if "bounding" (default) only NA values above and below the range of non-NA values are filled, otherwise all values are filled.
#' @param strict be strict (require data.frame to conform to pdb format with occurrence_type column containing occ
#' @param ... additional parameters to pass on to FUN
#' @return Output depends on the values of FUN1, ret, raw and whether or not any additional parameters are passed on to FUN1. If ret is "occurrences" or "binned_occurrences", occ is returned with an additional collumn named "stg_n" added to each occurrence table. If ret is "timescale" or "stratigraphy", the stratigraphic table with bin numbers added is returned. Otherwise, if ret is "diversity", the output can vary depending on additional settings. Under the standard settings, it is a data.frame containing as its first column "x" the mean age of each bin, followed by the bin number and maximum and minimum ages of each bin, and the diversity estimates drawn on the chosen parameter as returned by FUN1. If the output option is supplied to FUN1 and FUN1 is subsample(), then specifying output="list" results in a list of divDyn data.frames for all iterations of subsample. If raw==FALSE, apply_divDyn will attempt to simplify this into a list containing one data.frame per taxon, with the quantiles (confidence level chosen via level), mean and median as well as coverage for each bin. If raw==TRUE, then the output of FUN1 for each occurrence dataset is directly copied into a list() object and that object becomes the output. Specifying FUN=NULL, for example, will return a list with all the raw subsampled datasets.
#' @export apply_divDyn

apply_divDyn<-function(occ,subset_occ=NULL, strat=NULL, blocky=FALSE, agecols=c("lag","eag"), tax="tna", def_level=4, minbin=3, stat="divRT", FUN1=divDyn::subsample, v=FALSE, na=NA, unify_length=TRUE, fill.na="bounding",strict=FALSE,ret="diversity", drop.insufficient=FALSE, raw=FALSE,level=0.9,...){
raw2<-FALSE #set variable that determines output if confidence bands are returned through output="list" and raw=FALSE
match.arg(ret,c("diversity","occurrences","binned_occurrences","timescale","stratigraphy","coverage"))->ret #determine what to return
list(...)->FUN1.args

#set confidence level for CIs
if(level>1 | level<0) level<-0.9
level<-c(0+(1-level)/2,0.5,1-(1-level)/2)


if(is.null(strat) & exists("phanerozoic")) strat<-phanerozoic
if(is.null(strat) & !exists("phanerozoic")) strat<-c(4600,-10)

if(is.numeric(strat) && length(strat)>1){ #generate diversity estimates at regular intervals if strat is a numeric vector giving the start time and resolution
def_level<-1
strat_tmp<-seq(strat[1],0,-abs(strat[2]))
if(v) message(strat_tmp[length(strat_tmp)])
if(strat_tmp[length(strat_tmp)]==0) strat_tmp[-length(strat_tmp)]->strat_tmp

strat<-data.frame(interval=rev(seq_along(strat_tmp)), bottom=strat_tmp)
strat<-new_geotimescale(strat, bottom_name="bottom", top0=0)
if(v) print(strat)
}

divDyn_bin(occ=NULL, strat, def_level=def_level,agecols=agecols,v=FALSE,ret="strat")->strat #add bin numbers to strat
if(v) print(strat)

if(!is.list(occ) | is.data.frame(occ)){
if(v) message("coercing occ to list()")
list(occ=occ)->occ
if(v) print(names(occ))
}

names(occ)->Nocc
logical(length(Nocc))->occ_index

if(is.null(subset_occ)) Nocc->subset_occ
if(inherits(subset_occ,"phylo")) subset_occ$tip.label->subset_occ


    for(i in 1:length(Nocc)){#go over entries in occ, determine if they are occurrence tables and within the desired subset, save to occ_index
    (is.data.frame(occ[[i]]) | is.matrix(occ[[i]])) && all(c(tax,agecols)%in%colnames(occ[[i]])) && Nocc[i]%in%subset_occ -> occ_index[i]
    if(strict==TRUE && occ_index[i] && "record_type"%in%colnames(occ[[i]]) && occ[[i]][1,"record_type"]!="occ") occ_index[i]<-FALSE

    if(v){
    message(i)
    message(Nocc[i])
    message(nrow(occ[[i]])," rows")
    message("is.data.frame: ", is.data.frame(occ[[i]]))
    message("is.matrix: ", is.matrix(occ[[i]]))
    message( paste(c(tax,agecols),collapse=", ")," in colnames: ", all(c(tax,agecols)%in%colnames(occ[[i]])))
    message("in subset: ",Nocc[i]%in%subset_occ)
    message("usable dataframe found? ",occ_index[i])
    }

    }
    if(v) message("selected dataframes: ", paste(Nocc[occ_index],collapse=", "))


for(i in 1:sum(occ_index)){##time-bin all relevant dataframes
Nocc[occ_index][i]->I
occ[[I]]<-divDyn_bin(occ[[I]],strat,def_level=def_level,agecols=agecols,v=FALSE,ret="occ")
if(ret%in%c("occurrences","binned_occurrences","timescale","stratigraphy")) message(I," stg_n length: ",length(unique(occ[[I]]$stg_n)))
}


if(!(ret%in%c("occurrences","binned_occurrences","timescale","stratigraphy"))){##only run these computationally intensive steps if diversity or coverage should actually be returned
#build divdyn matrix
list()->dd

#starting points for lower and upper stage boundaries when creating table
ustg<-1
lstg<-1

for(i in 1:sum(occ_index)){##main taxon - diversity loop I
Nocc[occ_index][i]->I
message(I," stg_n length: ",length(unique(occ[[I]]$stg_n)))

if(length(unique(occ[[I]]$stg_n))>=minbin){

##apply FUN1
d <-tryCatch({FUN1(x=occ[[I]], bin="stg_n", tax=tax,...)}, error=function(e){return(paste("error:", e$message))},
warning=function(w){return(paste("warning:", w$message))
}) #, coll="collection_no"

U <- goodsU(occ[[I]], bins="stg_n", allbins=sort(unique(strat$stg_n)), tax=tax) ##get coverage for each bin of taxon I

if(drop.insufficient==TRUE){
if("q" %in%names(FUN1.args) & is.numeric(U)){
U<=FUN1.args$q->Usmallerq
}else{drop.insufficient<-FALSE
warning("comparison of goods U and quorum failed, proceeding without post hoc check of coverage")}}

##extract data if successful
if(is.list(d) & !is.data.frame(d) & !is.matrix(d)){## list() object returned as d

if("output"%in%names(FUN1.args) && FUN1.args$output=="list" &&"results"%in%names(d)){
if(v) message(I,": detected divDyn tables with dimensions:")
if(v) print(unique(unlist(lapply(d$results,FUN=dim))))

if(!raw){
if(v) message("concatenation of column ",stat, " as results_summarized")
raw2<-TRUE
#pull out the relevant stat into one single table
d$results_summarized <- as.data.frame(do.call(cbind, lapply(d$results, `[[`, stat)))
d$results[[1]]$stg_n->binning_var->rownames(d$results_summarized)
d$results_summarized->d

apply(X=d, MARGIN=1, FUN=mean, na.rm=T)->d_ #save arithmetic mean values
as.data.frame(t(apply(X=d, MARGIN=1, FUN=quantile, na.rm=T, probs=level)))->d #save quantiles at selected confidence level

colnames(d)<-paste0(c("lower","median","upper"),level)
d$mean<-d_[rownames(d)] #write mean into same table

if(drop.insufficient && exists("U") && is.numeric(U)){ 
##drop all values in bins with insufficient coverage to NA, if desired
d_old<-d
d[U[binning_var]<FUN1.args$q,]<-NA
if(v){
message("d before and after dropping insufficiently covered bins")
print(cbind(d_old,d,U[binning_var]))
}
}

#construct dataframe with abs. ages from strat
data.frame(x=NA, stg_n=seq(min(strat$stg_n),max(strat$stg_n),1), xmax=NA, xmin=NA, mean=NA, median=NA, lower=NA, upper=NA)->d_
rownames(d_)<-d_$stg_n

for(l in d_$stg_n){##concatenate list contents in d into data.frame d_
which(strat$stg_n==l)->strat_index
mean(c(max(strat$bottom[strat_index],na.rm=TRUE),min(strat$top[strat_index],na.rm=TRUE)))->d_$x[d_$stg_n==l]
max(strat$bottom[strat_index],na.rm=TRUE)->d_$xmax[d_$stg_n==l]
min(strat$top[strat_index],na.rm=TRUE)->d_$xmin[d_$stg_n==l]
d_[,"lower"]<-d[which(binning_var==l),1]
}
d_[binning_var,"lower"]<-d[,1]
d_[binning_var,"median"]<-d[,2]
d_[binning_var,"upper"]<-d[,3]
d_[binning_var,"mean"]<-d[,"mean"]
d_$coverage<-U[d_$stg_n]
attr(d_,"quantile_level")<-level
d<-d_
}


}

d->dd[[I]] #save for output

}else if((is.data.frame(d) | is.matrix(d))){ ## data.frame returned as d
if(v) message(nrow(d))
dd[[I]]<-d[,c("stg_n",stat)]

if(drop.insufficient && exists("U") && is.numeric(U)) U<-U[dd[[I]]$stg_n] ##drop values with insufficient coverage to NA, if desired
if(ret=="coverage") dd[[I]][,stat]<-U[dd[[I]]$stg_n]

if(drop.insufficient && exists("U") && is.numeric(U)) dd[[I]][U<FUN1.args$q,stat]<-NA ##drop values with insufficient coverage to NA, if desired
if(v && exists("U")){#status message about coverage
message("coverage for ",I)
print(U)
if("q" %in%names(FUN1.args) & is.numeric(U)){ message("below q? (", FUN1.args$q,")")
print(Usmallerq)
message("bins ", paste(which(Usmallerq),collapse=","), " did not meet quorum and will be set to NA")
}
}

rownames(dd[[I]])<-dd[[I]]$stg_n

if(min(dd[[I]]$stg_n,na.rm=TRUE)<ustg) min(dd[[I]]$stg_n,na.rm=TRUE)->ustg
if(max(dd[[I]]$stg_n,na.rm=TRUE)>lstg) max(dd[[I]]$stg_n,na.rm=TRUE)->lstg

}else{FALSE->dd[[I]]
warning(I,": No valid results dataframe or list found")
if(exists("d")) print(d)}

}else{#if minimum bin number not reached
FALSE->dd[[I]]
warning(paste0(I,":n of bins (",length(unique(occ[[I]]$stg_n)),") is less than minbin (",minbin,")"))
if(exists("d")) print(d)}
}##main taxon - diversity loop

if(unify_length){
lstg<-max(strat$stg_n)
ustg<-min(strat$stg_n)
}
if(v) message("bins from ", lstg, " to ", ustg)

    if(raw==FALSE && raw2==FALSE){ ## if neither raw is true, format diversity stat based on data.frame in a single table

    data.frame(x=NA,stg_n=seq(ustg,lstg,1),xmax=NA,xmin=NA)->dd_

    rownames(dd_)<-dd_$stg_n

        for(i in dd_$stg_n){##concatenate list contents in dd into a single data.frame dd_
    which(strat$stg_n==i)->strat_index
    mean(c(max(strat$bottom[strat_index],na.rm=TRUE),min(strat$top[strat_index],na.rm=TRUE)))->dd_$x[dd_$stg_n==i]
    max(strat$bottom[strat_index],na.rm=TRUE)->dd_$xmax[dd_$stg_n==i]
    min(strat$top[strat_index],na.rm=TRUE)->dd_$xmin[dd_$stg_n==i]
        }

for(i in names(dd)){ ##write named columns in dd_ for each taxon found in dd
if(!is.logical(dd[[i]]) && (is.data.frame(dd[[i]]) | is.matrix(dd[[i]])) && all(c("stg_n",stat) %in% colnames(dd[[i]]))) dd[[i]][dd_$stg_n,2]->dd_[i] #only save values from data.frames
}

if(!is.na(na)) for(i in 3:ncol(dd_)){#fill na values for plotting
dd_$stg_n[which(!is.na(dd_[,i]))] -> NotNA
if(fill.na=="bounding") which(dd_$stg_n<min(NotNA,na.rm=TRUE) | dd_$stg_n>max(NotNA,na.rm=TRUE) ) -> fillNA else which(is.na(dd_[,i])) -> fillNA
message("filling entries ", paste(fillNA,collapse=", ")," with ", na,"s")
dd_[fillNA,i]<-nad
}

if(dd_[1,1]==0){ #drop first bin if centered on 0
if(v) message("first bin is centered on 0 and is therefore dropped")
dd_<-dd_[-1,]}

if(blocky) blockdiv(dd_)->dd_ #make "blocky" dataframe with each diversity value repeated at top and bottom of bin for plotting convenience
}
}

##return results
if(ret%in%c("occurrences","binned_occurrences")){ return(occ) }else if(ret%in%c("stratigraphy","timescale")){ return(strat) }else if(raw==FALSE & raw2==FALSE){ return(dd_) }else{ return(dd)}
}##



##function blockdiv()
#' convert a data.frame containing diversity estimates by mean age to a data.frame containing two rows for each bin, one at the lower and one at the upper boundary, for purposes of plotting
#' @param divtab diversity table as output by apply_divDyn, should contain x (mean age) and optionally xmax and xmin values for each diversity estimate. If xmin and xmax values cannot be found, an attempt is made to determine the regular interval at which x is spaced.
#' @param x name of the column containing the ages
#' @param xmax name of the column containing the maximum ages of each bin
#' @param xmin name of the column containing the minimum ages of each bin
#' @param tol Tolerance value to subtract from the age of the lower boundary of each bin to make ages continuous and make sure bins remain ordered correctly if ordered by another function
#' @param v verbosity setting
#' @return a data.frame with each row in divtap repeated and respective bottom and top ages substituted for x
#' @export blockdiv

blockdiv<-function(divtab, x="x", xmax="xmax", xmin="xmin", tol=1E-6, v=FALSE){

int_width0<-divtab[3,x]-divtab[2,x]
int_width1<-divtab[2,x]-divtab[1,x]

if(int_width0<0){ #order ascending age
divtab[order(divtab[,x]),]->divtab
}

blocktab<-rbind(divtab,divtab)
lookup<-matrix(c(1:nrow(blocktab)),byrow=TRUE,ncol=2)

if(xmax%in%colnames(divtab) & xmin%in%colnames(divtab)){ #if there are bottom and top ages

for(i in 1:nrow(divtab)){
int_width<-divtab[(i+1),x]-divtab[i,x]
divtab[i,]->tmp
rbind(tmp,tmp)->tmp
tmp[1,x]<-tmp[1,xmin]#top
tmp[2,x]<-tmp[2,xmax]-tol#bottom
blocktab[lookup[i,],]<-tmp
}

}else{#no bottom and top ages given for intervals, work with intervals of unit length

for(i in 1:nrow(divtab)){
int_width<-divtab[(i+1),x]-divtab[i,x]
divtab[i,]->tmp
rbind(tmp,tmp)->tmp
tmp[1,x]<-tmp[1,x]-0.5*int_width #top
tmp[2,x]<-tmp[2,x]+0.5*int_width-tol #bottom
blocktab[lookup[i,],]<-tmp
}

#handle a first segment of different length
int_width<-(blocktab[3,x]-divtab[1,x])*2
divtab[1,]->tmp
rbind(tmp,tmp)->tmp
tmp[1,x]<-tmp[1,x]-0.5*int_width #top
tmp[2,x]<-tmp[2,x]+0.5*int_width-tol #bottom
blocktab[lookup[1,],]<-tmp


if(v) message(int_width0)
if(v) message(int_width1)

}
if(v) print(lookup)

return(blocktab)
}##




##plot.geotimescale()
#' plot method for a geological timescale
#' @param x a stratigraphic table, either an object of class 'geotimescale', or
#' @param time.convert optional; function to apply to the ages in x to convert them to plotting space (e.g. in the case of plotting alongside a phylogenetic tree.
#' @param fromto vector of two numbers giving the left and right (or bottom and top, if horiz==TRUE) margins to plot the timescale to
#' @param levels levels of hierarchy to plot as column indices in x
#' @param horiz logical whether to plot horizontally (default FALSE)
#' @param v verbosity setting (default FALSE)
#' @param rotate logical or numeric vector indicating rotaton the labels of time intervals for each level of hierarchy. Default (NULL) causes the all but the last level (horiz==FALSE) or only the last level (for horiz==TRUE) to be rotated 90°.
#' @param widths manual settings for column or row (for horiz==TRUE) widths (in relative numbers), overrides default settings
#' @param width_adjust adjustment of default width difference between rotated and non-rotated columns/rows
#' @param text_range range within which to plot text; text that falls outside this range is omitted (useful for excluding Quarternary stages)
#' @param add logical, add to existing plot? (default NULL will add to open plotting device if available, specify TRUE/FALSE to override)
#' @param stratifill logical; use stratifill attribute to automatically generate fill colors (default=TRUE)
#' @param label_top logical; plot labels after all polygons are plotted to keep them on top at all times? (default=FALSE)
#' @param alpha_fill alpha channel value to be applied to fill colors
#' @param block_IDs Should repeated, disjunct occurrences of blocks of identical factor levels be treated and plotted as separate intervals?
#' @param abbr logical or numeric vector of character lengths names, can be vector with entry for each level
#' @param cex text size, can be vector with entry for each level
#' @param ... additional parameters to pass on to plot, polygon and text
#' @return nothing, but adds the plotted time scale to the current plotting device
#' @export plot.geotimescale
#' @method plot.geotimescale
#' @importFrom paleoDiv add.alpha
#' @examples
plot.geotimescale<-function(x, time.convert=identity, fromto=NULL, levels=c(1:4), horiz=FALSE, v=FALSE, rotate=NULL, widths=NULL, width_adjust=3, text_range=range(x$bottom), add=NULL, stratifill=TRUE, label_top=FALSE,alpha_fill=1,block_IDs=FALSE,abbr=NULL,cex=0.5,...){
list(...)->plot_args

between<-function(x,between) x<=max(between) & x>=min(between)

blockid<-function(x){
numeric(length(x))->xid
xidi<-1
xid[1]<-xidi
for(i in 2:length(x)){
if(x[i]!=x[(i-1)]) xidi+1->xidi
xid[i]<-xidi
}
xid
}

if(!inherits(x,"geotimescale")) new_geotimescale(x)->x
attr(x,"stratifill")->straticolors
if(!is.function(time.convert) && inherits(time.convert,"phylo")){
time.convert->open_tree
time.convert<-function(x) tsconv(x,open_tree)
}

time.convert(x$bottom)->x$bottom
time.convert(x$top)->x$top
time.convert(text_range)->text_range

if(!is.null(rotate)) rep(rotate,length(levels))[1:length(levels)]->rotate

#rotate text logic
if(is.null(rotate)){ rotate<-rep(TRUE,length(levels)) 
rotate[length(levels)]<-FALSE
if(horiz) !rotate->rotate
}
if(is.logical(rotate)){
rotate->rotatel
ifelse(rotate,90,0)->rotate
}else{
ifelse(rotate==0,FALSE,TRUE)->rotatel
}

if(is.null(add) & dev.cur() !=1 ) TRUE -> add else if(is.null(add) & dev.cur() == 1 ) FALSE -> add #check if plotting device already open

if(v) print(add)
#column or row widths
if(is.null(fromto)){ 
if(!add){c(0,1)->fromto

}else if(!horiz){
par("usr")->plotlim
abs(diff(range(plotlim[1:2])))->plotwidth
abs(diff(range(plotlim[3:4])))->plotheight
c(plotlim[1],plotlim[1]+plotwidth/8)->fromto

}else{
par("usr")->plotlim
abs(diff(range(plotlim[1:2])))->plotwidth
abs(diff(range(plotlim[3:4])))->plotheight

c(plotlim[3],plotlim[3]+plotheight/8)->fromto 


}
}


#plotting
if(!add){ #create standaloneplot
plot_args->plot_args1

if(!("xlim"%in%names(plot_args))) if(length(fromto)>1) plot_args1$xlim<-fromto[1:2]  else plot_args1$xlim<-c(0,fromto)
if(!("xlim"%in%names(plot_args)) && horiz==TRUE) plot_args1$xlim<-rev(range(c(x$bottom,x$top)))

if(!("ylim"%in%names(plot_args))) plot_args1$ylim<-rev(range(c(x$bottom,x$top)))
if(!("ylim"%in%names(plot_args)) && horiz==TRUE) if(length(fromto)>1) plot_args1$ylim<-fromto[1:2] else plot_args1$ylim<-c(0,fromto)

if(!("xlab"%in%names(plot_args))) plot_args1$xlab<-""
if(!("ylab"%in%names(plot_args))) plot_args1$ylab<-""

if(!("xaxt"%in%names(plot_args)) && horiz==FALSE) plot_args1$xaxt<-"n"
if(!("yaxt"%in%names(plot_args)) && horiz==TRUE) plot_args1$yaxt<-"n"
if(!("bty"%in%names(plot_args)) && horiz==TRUE) plot_args1$bty<-"n"

plot_args1$type<-"n"
plot_args1$y<-NA
plot_args1$x<-NA

do.call(plot, plot_args1)


}
par("usr")->plotlim
abs(diff(range(plotlim[1:2])))->plotwidth
abs(diff(range(plotlim[3:4])))->plotheight

if(length(fromto)==1){ if(horiz) fromto<-c(plotlim[3],fromto) else fromto<-c(plotlim[1],fromto)}

#define widths for timescale
length(levels)->nlev
abs(diff(range(fromto)))->width
if(v) print(fromto)
if(v) print(width)

if(is.null(widths)){ 
ifelse(rotatel, 1/nlev/width_adjust,1/nlev*width_adjust)->widths

if(horiz) ifelse(!rotatel, 1/nlev/width_adjust,1/nlev*width_adjust)->widths
if(v) print(widths)
}

widths/sum(widths)*width->widths
if(fromto[2]<fromto[1]) widths<-widths*-1
if(v) print(widths)

if(add & v) message("adding to existing plot") else if(v) message("creating standalone plot with par(\"usr\") = ",paste(plotlim,collapse=" "))

for(i in levels){ #loop through strat. hierarchy
which(levels==i)->i_

sum(widths[1:i_])+fromto[1]->lmar
if(i_>1) sum(widths[1:(i_-1)])+fromto[1]->umar else fromto[1]->umar


if(block_IDs){ #if disjunct intervals should be allowed, create unique IDs for blocks
blockid(x[,i])->x_blockids_i

tapply(c(x$top,x$bottom),factor(rep(x_blockids_i,2)),FUN=max)->maxes
tapply(c(x$top,x$bottom),factor(rep(x_blockids_i,2)),FUN=min)->mins
}else{
tapply(c(x$top,x$bottom),factor(rep(x[,i],2)),FUN=max)->maxes
tapply(c(x$top,x$bottom),factor(rep(x[,i],2)),FUN=min)->mins
}
mins[order(maxes)]->mins
maxes[order(maxes)]->maxes

names(maxes)->nam

##names
nam_<-nam
if(!is.null(abbr)){ #abbreviate names
if(length(abbr)==1 && abbr==TRUE) abbreviate(nam_)->nam_
if(length(abbr)==1 && is.numeric(abbr)) abbreviate(nam_,minlength=abbr)->nam_

if(length(abbr)>1 && length(abbr)>=length(levels) && abbr[i_]==TRUE) abbreviate(nam_)->nam_
if(length(abbr)>1 && length(abbr)>=length(levels) && is.numeric(abbr[i_])) abbreviate(nam_,minlength=abbr[i_])->nam_
}

##cex
if(!is.null(cex) && is.numeric(cex)){ #set text size
tcex<-cex
if(length(cex)>1 && length(cex)>=length(levels)) tcex<-cex[i_]

}else{tcex<-par("cex")}
if(is.na(tcex)) tcex<-par("cex")

if(block_IDs){ #if disjunct intervals should be allowed, look up proper names based on block ids
for(p in 1:length(nam)) nam[p] <- c(x[x_blockids_i==nam[p],i])[1]
}

for(j in 1:length(nam)){ #loop through each stratigraphic unit in given level of hierarchy

plot_args2<-plot_args

if(horiz){#horizontal plot
plot_args2$y<-c(umar, umar, lmar, lmar)
plot_args2$x<-c(maxes[j],mins[j],mins[j],maxes[j])
texthor<-mean(c(maxes[j], mins[j], mins[j], maxes[j]))
textvert<-mean(c(umar, umar, lmar, lmar))
}else{#vertical plot
plot_args2$x<-c(umar, umar, lmar, lmar)
plot_args2$y<-c(maxes[j],mins[j],mins[j],maxes[j])
texthor<-mean(c(umar, umar, lmar, lmar))
textvert<-mean(c(maxes[j], mins[j], mins[j], maxes[j]))
}

if( stratifill && "stratifill"%in%names(attributes(x)) && exists("straticolors") ){
if(nam[j] %in% names(straticolors)) plot_args2$col<-paleoDiv::add.alpha(straticolors[nam[j]],alpha_fill) else plot_args2$col<-paleoDiv::add.alpha("white",alpha_fill)

do.call(polygon, plot_args2)

}else{
if("fill"%in%names(plot_args2) & !("col"%in%names(plot_args2))){plot_args2$col<-plot_args2$fill
paleoDiv::add.alpha(plot_args2$fill,alpha_fill)->plot_args2$fill
}

if("col"%in%names(plot_args2)){
if(length(plot_args2$col)<length(nam)) rep(plot_args2$col,length(nam))[j]->plot_args2$col

#paleoDiv::add.alpha(plot_args2$col,alpha_fill)->plot_args2$col

if(v) message(nam[j])
}

do.call(polygon, plot_args2)
}

if(!is.null(text_range) && length(text_range>1)){
if(!label_top && between(mean(c(maxes[j], mins[j], mins[j], maxes[j])),text_range)) text(x=texthor,y=textvert, nam_[j], srt=rotate[i_], cex=tcex,...)
}
}#end loop through intervals 1 (polygons)

if(!is.null(text_range) && length(text_range>1)){
if(label_top) for(j in 1:length(nam)){ #loop through each stratigraphic unit in given level of hierarchy for labelling

plot_args2<-plot_args

if(horiz){#horizontal plot
plot_args2$y<-c(umar, umar, lmar, lmar)
plot_args2$x<-c(maxes[j],mins[j],mins[j],maxes[j])
texthor<-mean(c(maxes[j], mins[j], mins[j], maxes[j]))
textvert<-mean(c(umar, umar, lmar, lmar))
}else{#vertical plot
plot_args2$x<-c(umar, umar, lmar, lmar)
plot_args2$y<-c(maxes[j],mins[j],mins[j],maxes[j])
texthor<-mean(c(umar, umar, lmar, lmar))
textvert<-mean(c(maxes[j], mins[j], mins[j], maxes[j]))
}


if(between(mean(c(maxes[j], mins[j], mins[j], maxes[j])),text_range)) text(x=texthor,y=textvert, nam_[j], srt=rotate[i_], cex=tcex,...)
}#end loop through intervals 2 (labels)
}

}#end loop through hierarchy

}##


##data:
#based on Int’l Chronostratigraphic Chart v2024/10, see https://stratigraphy.org/
phanerozoic<-read.csv(text="era,period,epoch,stage,bottom
Cenozoic,Quaternary,Holocene,Meghalayan,0.0042
Cenozoic,Quaternary,Holocene,Northgrippian,0.0082
Cenozoic,Quaternary,Holocene,Greenlandian,0.0117
Cenozoic,Quaternary,Pleistocene,Late Pleistocene,0.129
Cenozoic,Quaternary,Pleistocene,Chibanian,0.774
Cenozoic,Quaternary,Pleistocene,Calabrian,1.8
Cenozoic,Quaternary,Pleistocene,Gelasian,2.58
Cenozoic,Neogene,Pliocene,Piacenzian,3.6
Cenozoic,Neogene,Pliocene,Zanclean,5.333
Cenozoic,Neogene,Miocene,Messinian,7.246
Cenozoic,Neogene,Miocene,Tortonian,11.63
Cenozoic,Neogene,Miocene,Serravallian,13.82
Cenozoic,Neogene,Miocene,Langhian,15.98
Cenozoic,Neogene,Miocene,Burdigalian,20.45
Cenozoic,Neogene,Miocene,Aquitanian,23.04
Cenozoic,Paleogene,Oligocene,Chattian,27.3
Cenozoic,Paleogene,Oligocene,Rupelian,33.9
Cenozoic,Paleogene,Eocene,Priabonian,37.71
Cenozoic,Paleogene,Eocene,Bartonian,41.03
Cenozoic,Paleogene,Eocene,Lutetian,48.07
Cenozoic,Paleogene,Eocene,Ypresian,56
Cenozoic,Paleogene,Paleocene,Thanetian,59.24
Cenozoic,Paleogene,Paleocene,Selandian,61.66
Cenozoic,Paleogene,Paleocene,Danian,66
Mesozoic,Cretaceous,Late Cretaceous,Maastrichtian,72.2
Mesozoic,Cretaceous,Late Cretaceous,Campanian,83.6
Mesozoic,Cretaceous,Late Cretaceous,Santonian,85.7
Mesozoic,Cretaceous,Late Cretaceous,Coniacian,89.8
Mesozoic,Cretaceous,Late Cretaceous,Turonian,93.9
Mesozoic,Cretaceous,Late Cretaceous,Cenomanian,100.5
Mesozoic,Cretaceous,Early Cretaceous,Albian,113.2
Mesozoic,Cretaceous,Early Cretaceous,Aptian,121.4
Mesozoic,Cretaceous,Early Cretaceous,Barremian,125.77
Mesozoic,Cretaceous,Early Cretaceous,Hauterivian,132.6
Mesozoic,Cretaceous,Early Cretaceous,Valanginian,137.05
Mesozoic,Cretaceous,Early Cretaceous,Berriasian,143.1
Mesozoic,Jurassic,Late Jurassic,Tithonian,149.2
Mesozoic,Jurassic,Late Jurassic,Kimmeridgian,154.8
Mesozoic,Jurassic,Late Jurassic,Oxfordian,161.5
Mesozoic,Jurassic,Middle Jurassic,Callovian,165.3
Mesozoic,Jurassic,Middle Jurassic,Bathonian,168.2
Mesozoic,Jurassic,Middle Jurassic,Bajocian,170.9
Mesozoic,Jurassic,Middle Jurassic,Aalenian,174.7
Mesozoic,Jurassic,Early Jurassic,Toarcian,184.2
Mesozoic,Jurassic,Early Jurassic,Pliensbachian,192.9
Mesozoic,Jurassic,Early Jurassic,Sinemurian,199.5
Mesozoic,Jurassic,Early Jurassic,Hettangian,201.4
Mesozoic,Triassic,Late Triassic,Rhaetian,205.7
Mesozoic,Triassic,Late Triassic,Norian,227.3
Mesozoic,Triassic,Late Triassic,Carnian,237
Mesozoic,Triassic,Middle Triassic,Ladinian,241.464
Mesozoic,Triassic,Middle Triassic,Anisian,247.2
Mesozoic,Triassic,Early Triassic,Olenekian,249.9
Mesozoic,Triassic,Early Triassic,Induan,251.9
Paleozoic,Permian,Lopingian,Changhsingian,254.14
Paleozoic,Permian,Lopingian,Wuchiapingian,259.8
Paleozoic,Permian,Guadalupian,Capitanian,265.1
Paleozoic,Permian,Guadalupian,Wordian,268.8
Paleozoic,Permian,Guadalupian,Roadian,274.4
Paleozoic,Permian,Cisuralian,Kungurian,272.3
Paleozoic,Permian,Cisuralian,Artinskian,283.5
Paleozoic,Permian,Cisuralian,Sakmarian,295
Paleozoic,Permian,Cisuralian,Asselian,298.9
Paleozoic,Carboniferous,Pennsylvanian,Gzhelian,303.7
Paleozoic,Carboniferous,Pennsylvanian,Kasimovian,307
Paleozoic,Carboniferous,Pennsylvanian,Moscovian,315.2
Paleozoic,Carboniferous,Pennsylvanian,Bashkirian,323.2
Paleozoic,Carboniferous,Mississippian,Serpukhovian,330.9
Paleozoic,Carboniferous,Mississippian,Visean,346.7
Paleozoic,Carboniferous,Mississippian,Tournaisian,358.9
Paleozoic,Devonian,Late Devonian,Famennian,372.2
Paleozoic,Devonian,Late Devonian,Frasnian,382.7
Paleozoic,Devonian,Middle Devonian,Givetian,387.7
Paleozoic,Devonian,Middle Devonian,Eifelian,393.3
Paleozoic,Devonian,Early Devonian,Emsian,407.6
Paleozoic,Devonian,Early Devonian,Pragian,410.8
Paleozoic,Devonian,Early Devonian,Lochkovian,419.62
Paleozoic,Silurian,Pridoli,Pridoli,422.7
Paleozoic,Silurian,Ludlow,Ludfordian,425
Paleozoic,Silurian,Ludlow,Gorstian,426.7
Paleozoic,Silurian,Wenlock,Homerian,430.6
Paleozoic,Silurian,Wenlock,Sheinwoodian,432.9
Paleozoic,Silurian,Llandovery,Telychian,438.6
Paleozoic,Silurian,Llandovery,Aeronian,440.5
Paleozoic,Silurian,Llandovery,Rhuddanian,443.1
Paleozoic,Ordovician,Late Ordovician,Hirnantian,445.2
Paleozoic,Ordovician,Late Ordovician,Katian,452.8
Paleozoic,Ordovician,Late Ordovician,Sandbian,458.2
Paleozoic,Ordovician,Middle Ordovician,Darriwilian,469.4
Paleozoic,Ordovician,Middle Ordovician,Dapingian,471.3
Paleozoic,Ordovician,Early Ordovician,Floian,477.1
Paleozoic,Ordovician,Early Ordovician,Tremadocian,486.85
Paleozoic,Cambrian,Furongian,Cambrian 10,491
Paleozoic,Cambrian,Furongian,Jiangshanian,494.2
Paleozoic,Cambrian,Furongian,Paibian,497
Paleozoic,Cambrian,Miaolingian,Guzhangian,500.5
Paleozoic,Cambrian,Miaolingian,Drumian,504.5
Paleozoic,Cambrian,Miaolingian,Wuliuan,506.5
Paleozoic,Cambrian,Cambrian Series 2,Cambrian 4,514.5
Paleozoic,Cambrian,Cambrian Series 2,Cambrian 3,521
Paleozoic,Cambrian,Terreneuvian,Cambrian 2,529
Paleozoic,Cambrian,Terreneuvian,Fortunian,538.8
Neoproterozoic,Ediacaran,Ediacaran,Ediacaran,635
Neoproterozoic,Cryogenian,Cryogenian,Cryogenian,720")

phanerozoic<-new_geotimescale(phanerozoic)

#example usage:
#plot(phanerozoic,horiz=T,add=F,border="white",lwd=0.5,col=add.alpha("black"), text_range=c(600,15),xlim=c(360,295))
