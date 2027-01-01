
####
# Libraries ----

library(easypackages)

devtools::install_github("tidyverse/googlesheets4")

easypackages::libraries("bulkreadr","lubridate","googledrive","googlesheets4",
                        "PDE","tidyr","stringr","dplyr","knitr","gridExtra",
                        "PVplr","rstudioapi","grid","kableExtra","magick","readxl",
                        "matrixStats","tidyverse","glue","grDevices","scales",
                        "ggpp","r2symbols",'crayon')

setwd('Ornitho/BirdsSeenIn2026 challenge/')

####
# Import datasets ----

africa=read_sheet("17sdMV3SYc9Kbphd3i_bxf5ojixibVs-OI0MCOhQxvaU", 1, col_types = "c")
2
africa=africa[order(africa$`Species (Scientific)`),]

nc_america=googlesheets4::read_sheet("17sdMV3SYc9Kbphd3i_bxf5ojixibVs-OI0MCOhQxvaU", 2, col_types = "c")
nc_america=nc_america[order(nc_america$`Species (Scientific)`),]

s_america=googlesheets4::read_sheet("17sdMV3SYc9Kbphd3i_bxf5ojixibVs-OI0MCOhQxvaU", 3, col_types = "c")
s_america=s_america[order(s_america$`Species (Scientific)`),]

asia=googlesheets4::read_sheet("17sdMV3SYc9Kbphd3i_bxf5ojixibVs-OI0MCOhQxvaU", 4, col_types = "c")
asia=asia[order(asia$`Species (Scientific)`),]

europe=googlesheets4::read_sheet("17sdMV3SYc9Kbphd3i_bxf5ojixibVs-OI0MCOhQxvaU", 5, col_types = "c")
europe=europe[order(europe$`Species (Scientific)`),]

oceania=googlesheets4::read_sheet("17sdMV3SYc9Kbphd3i_bxf5ojixibVs-OI0MCOhQxvaU", 6, col_types = "c")
oceania=oceania[order(oceania$`Species (Scientific)`),]

list_species=googlesheets4::read_sheet("17sdMV3SYc9Kbphd3i_bxf5ojixibVs-OI0MCOhQxvaU", 7, col_types = "c")
list_species=list_species[,c(1,2)]
list_species=na.omit(list_species)
names(list_species)[c(1,2)]=c('Species (Scientific)',"Species (English)")
list_species=list_species[order(list_species$`Species (Scientific)`),]

# Merge datasets 

world=left_join(list_species, africa, by=c(names(africa)[1],names(africa)[2]))
world=left_join(world, s_america, by=c(names(africa)[1],names(africa)[2]))
world=left_join(world, nc_america, by=c(names(africa)[1],names(africa)[2]))
world=left_join(world, asia, by=c(names(africa)[1],names(africa)[2]))
world=left_join(world, europe, by=c(names(africa)[1],names(africa)[2]))
world=left_join(world, oceania, by=c(names(africa)[1],names(africa)[2]))

world = world %>% mutate_if(is.character,as.factor)

comb_year=c("21","22","23","24","25","26",
            "21_22","21_23","21_24",'21_25','21_26',"22_23","22_24","23_24","22_25",
            '22_26',"23_25","23_26","24_25",'24_26','25_26',
            "21_22_23","21_22_24", "21_23_24", "21_22_25","21_22_26","22_23_24", "21_23_25", 
            "21_23_26","21_24_25","21_24_26", "21_25_26","22_23_25","22_23_26",
            "22_24_25","22_24_26","22_25_26","23_24_25","23_24_26","23_25_26","24_25_26",
            "21_22_23_24","21_22_23_25","21_22_23_26","21_22_24_25","21_22_24_26","21_22_25_26", 
            "21_23_24_25","21_23_24_26","21_23_25_26","21_24_25_26", "22_23_24_25",              
            "22_23_24_26","22_23_25_26","22_24_25_26","23_24_25_26",                             
            "21_22_23_24_25",'21_22_23_24_26',"21_22_23_25_26",'21_23_24_25_26',
            "21_22_24_25_26",'22_23_24_25_26',
            '21_22_23_24_25_26')

# Checking for mistyping

for (p in 3:247){
  
  d=levels(world[[p]])
  
  if(all_na(world[,p])){
    next
  }
  if(all(d %in% comb_year)){                                                                
    next
  }
  
  else{
    
    stop("Wrong value(s) in column '",names(world[p]),"'")
  }
}

####
# Top 40 & more ----

## Top 40 ----

df_last_week=readxl::read_xlsx('country_tally_2026-12-27.xlsx',
                        col_names = c("Countries","No. Species"))

top=NA
top26=NA
Countries=names(world)[3:247]

for (i in 3:ncol(world)){
  
  
  if(is.integer(grep("26", world[[i]])) && length(grep("26", world[[i]])) == 0){
    
    top[i-2]=NA
    top26[i-2]=NA
    
  }
  
  else {
    
    p=grep("26", world[[i]])
    q=grep("2[0-9]", world[[i]])
    
    top[i-2]=paste(length(world[p,][[i]])," (",length(world[q,][[i]]),")", sep = '')
    top26[i-2]=length(world[p,][[i]]) 
    
  }
}

df=data.frame(Countries,top, top26)

names(df)[2]='# Species \n(total 21-26)'
df=df[order(df$top26,decreasing = T),]
df=df[,-3]

### adding the titles in leaderboard ---- 

df$Countries[which(df$Countries %in% 'India')]=paste0(df$Countries[which(df$Countries %in% 'India')], " ", "⭐")
df$Countries[which(df$Countries %in% 'Brazil')]=paste0(df$Countries[which(df$Countries %in% 'Brazil')], " ", "⭐⭐⭐⭐")


for (i in 1:length(df$Countries)){
  
  last_rank=which(df_last_week$Countries %in% df$Countries[i])
  rank=i
  dif=rank-last_rank
  
  if(length(dif) %in% 0 & length(rank) %in% 0){next}

  if(length(dif) %in% 0 & rank > 0){
    df$Countries[i]=as.character(paste0(df$Countries[i], "*  "))
    next
  }
  
  if(dif < 0 & length(dif) > 0){
    df$Countries[i]=as.character(paste0(df$Countries[i], '     ', "↑  "))
  }
  
  if(dif == 0 & length(dif) > 0){
    df$Countries[i]=as.character(paste0(df$Countries[i], '     ', "= "))
  }
  
  if(dif > 0 & length(dif) > 0){
    df$Countries[i]=as.character(paste0(df$Countries[i], '     ', "↓  "))
  }
  
}  

df$Countries=as.factor(df$Countries)
df=na.omit(df)
row.names(df)=seq(1,nrow(df),1)

df2=cbind(df[c(1:10),],df[c(11:20),],df[c(21:30),],df[c(31:40),])
# row.names(df2)=seq(1,nrow(df2),1)
names(df2)=c('Top 1-10','# Species \n(total 21-26)', 'Top 11-20', '# Species \n(total 21-26)',
             'Top 21-30',' # Species \n(total 21-26)', 'Top 31-40', '# Species \n(total 21-26) ')


# Top 40 pdf

df.col=data.frame(color=c("white", "#D4D4D4"),
           stringsAsFactors = FALSE)

tdf=ttheme_gtdefault(
  core=list(bg_params = list(fill = df.col$color, col=NA)),
colhead = list(fg_params=list(col="black"),bg_params=list(fill="#65A8FF", col=NA)),
rowhead=list(bg_params=list(fill="white")))

png(paste("Tops/A1_top40","_",Sys.Date(),".png", sep = ""), 
    height = 550, 
    width = 2200, 
    res = 200)
grid.table(df2, theme=tdf)
dev.off()

## Top 41 - 138 pdf ----

df3=cbind(df[c(41:72),], df[c(73:104),], df[c(105:136),],df[c(137:168),])
row.names(df3)=seq(41, 72, 1)
names(df3)=c('Top 41-72','# Species \n(total 21-24)', 'Top 73-104', '#  Species \n(total 21-24)',
             'Top 105-136',' # Species \n(total 21-24)', 'Top 137-168', '# Species \n(total 21-24) ')

png(paste("Tops/A2_top41_",length(df$Countries),"_",Sys.Date(),".png", sep = ""), 
    height = 1500, 
    width = 3000, 
    res = 200)
grid.table(df3, theme=tdf)
dev.off()

####
# Evolution species during year ----

tally_world=readxl::read_excel("country_tally_2026-12-27.xlsx")

# Summary per country ----

# Delete previous files in folder

fn=list.files("Country lists",full.names = T)

# Check its existence & delete file if it exists

if (all(file.exists(fn))) {      
  
  file.remove(fn)
  
}

# Progress bar 

pb <- txtProgressBar(min = 0,      # Minimum value of the progress bar
                     max = length(names(world)[3:247]),      # Maximum value of the progress bar
                     style = 3,    # Progress bar style (also available style = 1 and style = 2)
                     width = 50,   # Progress bar width. Defaults to getOption("width")
                     char = "=")

key=0

for (i in names(world)[3:247]){
  
  if(all_na(world[,which(names(world) %in% i)])){ next }
  
  else {
    
    key=key+1
    
    column=as.numeric(which(names(world) %in% i))
    
    my_table = data.frame(world$`Species (Scientific)`[grep("2[0-9]",
                                                            world[[column]])], 
                          world$`Species (English)`[grep("2[0-9]", 
                                                         world[[column]])], 
                          as.character(world[grep("2[0-9]",
                                                  world[[column]]),][[column]]),
                          NA)
    
    # Changing column names
    
    names(my_table) = c("Species (Scientific)", "Species (English)", 
                        paste("Recorded for",i,"in #BirdsSeenIn2026 challenge"),
'Recorded in the challenge since 2021')
    
# Adding all-year records column
if(TRUE %in% (my_table[,3] %in% "21_22_23_24_25_26")){
  my_table[which(my_table[,3] %in% "21_22_23_24_25_26"),4] = "All years"
  my_table[-c(which(my_table[,3] %in% "21_22_23_24_25_26")),4] = paste(
    gsub("_", ' ', my_table[-c(which(my_table[,3] %in% "21_22_23_24_25_26")),3]),
    sep = "")
}else{
  my_table[,4] = paste(gsub("_", " ",
                            my_table[,3]),
                       sep = "")
}
for (k in 1:length(my_table[,4])){
  if(my_table[k,4] %in% "All years"){next}
  else{
    my_table[k,4]=paste0(c(21, 22, 23, 24, 25, 26) %in% strsplit(my_table[k,4],' ')[[1]],collapse = ' ')
    my_table[k,4]=gsub("TRUE", " X ", my_table[k,4])
    my_table[k,4]=gsub("FALSE"," O ",my_table[k,4])
  }
}
# Adding species names in 2025 records column
my_table[grep("26", my_table[,3]), 3] = paste(my_table$`Species (Scientific)`[grep("26", my_table[,3])],
                                              '-',
                                              my_table$`Species (English)`[grep("26", my_table[,3])])
my_table[grep("2[0-9]", my_table[,3]), 3] = ""

# Adding the total number of species to tally_world

tally_world[12,which(names(tally_world) %in% i)]=length(my_table$`Species (Scientific)`[which(!my_table[[3]] %in% "")])

# Printing the summary in pdf to ./Country_lists

long=nrow(my_table)
npage=ceiling(long/67)
pdf(paste("Country lists/",i,"_",length(my_table[which(!my_table[[3]] %in% ""),3])
          ,"_species_",Sys.Date(),".pdf", sep=""), height=16, width=12)
if(long < 68){
  idx= seq(1:nrow(my_table))
  grid.table(my_table[idx,], theme=tdf)
}
if (long >= 68){
  idx= seq(1:67)
  grid.table(my_table[idx,], theme=tdf)
  for (k in 2:npage){
    grid.newpage()
    if(k*67 <= nrow(my_table)){
      idx= seq(1+((k-1)*67), k*67)}
    else {
      idx= seq(1+((k-1)*67), nrow(my_table))
    }
    grid.table(my_table[idx,], theme=tdf)
  }
}
for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}
}
setTxtProgressBar(pb, as.numeric(which(names(world) %in% i)))
}

## Upload files into drive folder ----
#
# Remove old files from previous week in googledrive

drive_files=drive_ls(as_dribble("https://drive.google.com/drive/folders/1bW3nqESeQGLqOZYdp3BoNdDn98MZfa5C"))
drive_files=drive_files[order(drive_files$name),]
drive_files=drive_files$name[-c(grep("^0[0-9]_",drive_files$name))]
drive_files=drive_files[-c(grep("Country species 2021-2026",drive_files))]
drive_rm(drive_files)
local_files = list.files("~/Ornitho/BirdsSeenIn2026 challenge/Country lists/", full.names = T)
# local_files=local_files[-c(grep("^0[0-9]_", drive_files$name))]
files= map(local_files,
           ~drive_upload(.x,
                         path = as_dribble("https://drive.google.com/drive/folders/1bW3nqESeQGLqOZYdp3BoNdDn98MZfa5C")))

# Blank lists - Continents ----

## All time ----

blank_world <- world[!apply(world, 1, function(x) {any(x %in% comb_year)}),]
blank_world=blank_world[,c(1,2)]
long=nrow(blank_world)
npage=ceiling(long/67)
pdf(paste("Country lists/07_Blanks_World_2021-2026_",nrow(blank_world)
          ,"_species_",Sys.Date(),".pdf", sep=""), height=14, width=5.7)
idx= seq(1:67)
grid.table(blank_world[idx,], theme=tdf)
for (k in 2:npage){
  grid.newpage()
  if(k*67 <= nrow(blank_world)){
    idx=seq(1+((k-1)*67), k*67)
  }
  else {
    idx=seq(1+((k-1)*67), nrow(blank_world))
  }
  grid.table(blank_world[idx,], rows=idx, theme=tdf)
}
for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}

## 2026 ----

### World ----

blank_world_26 <- world[!apply(world, 1, function(x) {any(x %in% comb_year[grep("26",comb_year)])}),]
blank_world_26=blank_world_26[,c(1,2)]
long=nrow(blank_world_26)
npage=ceiling(long/67)
pdf(paste("Country lists/08_Blanks_World_2026_",nrow(blank_world_26)
          ,"_species_",Sys.Date(),".pdf", sep=""), height=14, width=5.7)
idx= seq(1:67)
grid.table(blank_world_26[idx,], theme=tdf)
for (k in 2:npage){
  grid.newpage()
  if(k*67 <= nrow(blank_world_26)){
    idx=seq(1+((k-1)*67), k*67)
  }
  else {
    idx=seq(1+((k-1)*67), nrow(blank_world_26))
  }
  grid.table(blank_world_26[idx,], rows=idx, theme=tdf)
}
for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}

### Africa ----

blank_africa_26 <- africa[!apply(africa, 1, function(x) {any(x %in% comb_year[grep("26",comb_year)])}),]
blank_africa_26=blank_africa_26[,c(1,2)]
long=nrow(blank_africa_26)
npage=ceiling(long/67)
pdf(paste("Country lists/01_Blanks_2026_Africa_",nrow(blank_africa_26)
          ,"_species_",Sys.Date(),".pdf", sep=""), height=14, width=5.5)
idx= seq(1:67)
grid.table(blank_africa_26[idx,], theme=tdf)
for (k in 2:npage){
  grid.newpage()
  if(k*67 <= nrow(blank_africa_26)){
    idx= seq(1+((k-1)*67), k*67)
  }
  else {
    idx= seq(1+((k-1)*67), nrow(blank_africa_26))
  }
  grid.table(blank_africa_26[idx,], rows=idx, theme=tdf)
}

### Asia ----

for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}
blank_asia_26 <- asia[!apply(asia, 1, function(x) {any(x %in% comb_year[grep("26",comb_year)])}),]
blank_asia_26=blank_asia_26[,c(1,2)]
long=nrow(blank_asia_26)
npage=ceiling(long/67)
pdf(paste("Country lists/02_Blanks_2026_Asia_",nrow(blank_asia_26)
          ,"_species_",Sys.Date(),".pdf", sep=""), height=14, width=5.5)
idx= seq(1:67)
grid.table(blank_asia_26[idx,], theme=tdf)
for (k in 2:npage){
  grid.newpage()
  if(k*67 <= nrow(blank_asia_26)){
    idx= seq(1+((k-1)*67), k*67)
  }
  else {
    idx= seq(1+((k-1)*67), nrow(blank_asia_26))
  }
  grid.table(blank_asia_26[idx,], rows=idx, theme=tdf)
}
for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}

### Europe ----

blank_europe_26 <- europe[!apply(europe, 1, function(x) {any(x %in% comb_year[grep("26",comb_year)])}),]
blank_europe_26=blank_europe_26[,c(1,2)]
long=nrow(blank_europe_26)
npage=ceiling(long/67)
pdf(paste("Country lists/06_Blanks_2026_Europe_",nrow(blank_europe_26)
          ,"_species_",Sys.Date(),".pdf", sep=""), height=14, width=5.5)
idx= seq(1:67)
grid.table(blank_europe_26[idx,], theme=tdf)
for (k in 2:npage){
  grid.newpage()
  if(k*67 <= nrow(blank_europe_26)){
    idx= seq(1+((k-1)*67), k*67)
  }
  else {
    idx= seq(1+((k-1)*67), nrow(blank_europe_26))
  }
  grid.table(blank_europe_26[idx,], rows=idx, theme=tdf)
}
for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}

### N America ----

blank_nc_america_26 <- nc_america[!apply(nc_america, 1, function(x) {any(x %in%
                                                                           comb_year[grep("26",comb_year)])}),]
blank_nc_america_26=blank_nc_america_26[,c(1,2)]
long=nrow(blank_nc_america_26)
npage=ceiling(long/67)
pdf(paste("Country lists/03_Blanks_2026_North_America_",nrow(blank_nc_america_26)
          ,"_species_",Sys.Date(),".pdf", sep=""), height=14, width=5.5)
idx= seq(1:67)
grid.table(blank_nc_america_26[idx,], theme=tdf)
for (k in 2:npage){
  grid.newpage()
  if(k*67 <= nrow(blank_nc_america_26)){
    idx= seq(1+((k-1)*67), k*67)
  }
  else {
    idx= seq(1+((k-1)*67), nrow(blank_nc_america_26))
  }
  grid.table(blank_nc_america_26[idx,], rows=idx, theme=tdf)
}
for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}

### Oceania ----

blank_oceania_26 <- oceania[!apply(oceania, 1, function(x) {any(x %in% comb_year[grep("26",comb_year)])}),]
blank_oceania_26=blank_oceania_26[,c(1,2)]
long=nrow(blank_oceania_26)
npage=ceiling(long/67)
pdf(paste("Country lists/04_Blanks_2026_Oceania_",nrow(blank_oceania_26)
          ,"_species_",Sys.Date(),".pdf", sep=""), height=14, width=5.5)
idx= seq(1:67)
grid.table(blank_oceania_26[idx,], theme=tdf)
for (k in 2:npage){
  grid.newpage()
  if(k*67 <= nrow(blank_oceania_26)){
    idx= seq(1+((k-1)*67), k*67)
  }
  else {
    idx= seq(1+((k-1)*67), nrow(blank_oceania_26))
  }
  grid.table(blank_oceania_26[idx,], rows=idx, theme=tdf)
}
for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}

### S America ----

blank_s_america_26 <- s_america[!apply(s_america, 1, function(x) {any(x %in%
                                                                        comb_year[grep("26",comb_year)])}),]
blank_s_america_26=blank_s_america_26[,c(1,2)]
long=nrow(blank_s_america_26)
npage=ceiling(long/67)
pdf(paste("Country lists/05_Blanks_2026_South_America_",nrow(blank_s_america_26)
          ,"_species_",Sys.Date(),".pdf", sep=""), height=14, width=5.5)
idx= seq(1:67)
grid.table(blank_s_america_26[idx,], theme=tdf)
for (k in 2:npage){
  grid.newpage()
  if(k*67 <= nrow(blank_s_america_26)){
    idx= seq(1+((k-1)*67), k*67)
  }
  else {
    idx= seq(1+((k-1)*67), nrow(blank_s_america_26))
  }
  grid.table(blank_s_america_26[idx,], rows=idx, theme=tdf)
}
for (j in dev.list()[1]:dev.list()[length(dev.list())]) {
  dev.off()
}

# Complete species 2021-2026 ----

## Top 40 ----

top=NA
top26=NA
Countries=names(world)[3:247]
for (i in 3:ncol(world)){
  if(is.integer(grep("21_22_23_24_25_26", world[[i]])) &&
     length(grep("21_22_23_24_25_26", world[[i]])) == 0){
    top[i-2]=NA
    top26[i-2]=NA
  }
  else {
    p=grep("21_22_23_24_25_26", world[[i]])
    q=grep("21_22_23_24_25", world[[i]])
    if(length(world[p,][[i]]) == length(world[q,][[i]])){
      top[i-2]=paste('Complete'," (",length(world[q,][[i]]),")", sep = '')
      top26[i-2]=length(world[p,][[i]])
    }else{
      top[i-2]=paste(length(world[p,][[i]])," (",length(world[q,][[i]]),")", sep = '')
      top26[i-2]=length(world[p,][[i]])
    }
  }
}
df=data.frame(Countries,top, top26)
df$Countries=as.factor(df$Countries)
df=df[order(df$top26,decreasing = T),]
df=df[,-3]
df=na.omit(df)
row.names(df)=seq(1,nrow(df),1)
df3=cbind(df[c(1:18),],df[c(19:36),],df[c(37:54),],df[c(55:72),])
names(df3)=c('Top 1-18','Species seen all years \n (possible species)', 'Top 19-36',
             ' Species seen all years \n (possible species)',
             'Top 37-54',' Species seen all years \n (possible species) ', 'Top 55-72',
             'Species seen all years \n  (possible species)')
tt <- ttheme_minimal()

# Top  pdf

png(paste("Tops/A3_top72_complete_species","_",Sys.Date(),".png", sep = ""),
    height = 1200,
    width = 3200,
    res = 200)
grid.table(df3, theme=tt)
dev.off()

# Country number species per year ----

# Delete previous files in folder

fn=list.files("~/Ornitho/BirdsSeenIn2026 challenge/Evol country/", full.names = T)

# Check its existence & delete file if it exists

if (all(file.exists(fn))) {
  file.remove(fn)
}
Y2021_sp=rep(NA,245)
Y2022_sp=rep(NA,245)
Y2023_sp=rep(NA,245)
Y2024_sp=rep(NA,245)
Y2025_sp=rep(NA,245)
Y2026_sp=rep(NA,245)
nb_sp=data.frame(Y2021_sp,Y2022_sp,Y2023_sp,Y2024_sp,Y2025_sp,Y2026_sp)
for(i in 3:(length(world)-6)){
  nb_sp$Y2021_sp[i-2]=length(grep("21",world[[i]]))
  nb_sp$Y2022_sp[i-2]=length(grep("22",world[[i]]))
  nb_sp$Y2023_sp[i-2]=length(grep("23",world[[i]]))
  nb_sp$Y2024_sp[i-2]=length(grep("24",world[[i]]))
  nb_sp$Y2025_sp[i-2]=length(grep("25",world[[i]]))
  nb_sp$Y2026_sp[i-2]=length(grep("26",world[[i]]))
}
rownames(nb_sp)=names(world)[3:247]
nb_sp=t(nb_sp)
nb_sp=as.data.frame(nb_sp)
for (i in 1:length(nb_sp)){
  x1=ggplot(nb_sp)+
    aes(c(2021,2022,2023,2024,2025,2026),nb_sp[[i]])+
    geom_col(fill = "lightyellow", colour = 'black', width = 0.5)+
    geom_label(aes(label=nb_sp[[i]]), size=2)+
    # geom_line(aes(c(2021,2022,2023,2024),rowMeans(x = nb_sp[4,])),
    #           colour = 'red')+
    scale_y_continuous(breaks = seq(0,1700,30),
                       labels = label_number(accuracy = 1))+
    scale_x_continuous(breaks=c(2021:2026))+
    labs(x="Years",
         y="Species count\n #BirdsSeenIn challenge",
         title = names(nb_sp[i]))+
    theme_classic()
  ggsave(plot = x1,
         filename = paste0("",names(nb_sp[i]),"_Number_species_",Sys.Date(),".png"),
         path = "Evol country",
         width = 4,
         height = 5)
}

# Number species 2021-2025 world ----

world$count21=NA
world$count22=NA
world$count23=NA
world$count24=NA
world$count25=NA
world$count26=NA
pb2 <- txtProgressBar(min = 0,      # Minimum value of the progress bar
                      max = length(world$`Species (Scientific)`),  # Maximum value of the progress bar
                      style = 3,    # Progress bar style (also available style = 1 and style = 2)
                      width = 50,   # Progress bar width. Defaults to getOption("width")
                      char = "=")
for(i in 1:length(world$`Species (Scientific)`)){
  if(length(grep("21",t(world[i,]))) %in% 0L){world$count21[i]=NA}
  if(TRUE %in% grepl("21",t(world[i,])) & !length(grep("21",t(world[i,]))) %in% 0L){
    world$count21[i]=1}
  if(length(grep("22",t(world[i,]))) %in% 0L){world$count22[i]=NA}
  if(TRUE %in% grepl("22",t(world[i,])) & !length(grep("22",t(world[i,]))) %in% 0L){
    world$count22[i]=1}
  if(length(grep("23",t(world[i,]))) %in% 0L){world$count23[i]=NA}
  if(TRUE %in% grepl("23",t(world[i,])) & !length(grep("23",t(world[i,]))) %in% 0L){
    world$count23[i]=1}
  if(length(grep("24",t(world[i,]))) %in% 0L){world$count24[i]=NA}
  if(TRUE %in% grepl("24",t(world[i,])) & !length(grep("24",t(world[i,]))) %in% 0L){
    world$count24[i]=1}
  if(length(grep("25",t(world[i,]))) %in% 0L){world$count25[i]=NA}
  if(TRUE %in% grepl("25",t(world[i,])) & !length(grep("25",t(world[i,]))) %in% 0L){
    world$count25[i]=1}
  if(length(grep("26",t(world[i,]))) %in% 0L){world$count26[i]=NA}
  if(TRUE %in% grepl("26",t(world[i,])) & !length(grep("26",t(world[i,]))) %in% 0L){
    world$count26[i]=1}
  else{next}
  setTxtProgressBar(pb2, i)
}
world$count21_26=NA
for(i in 1: length(world$`Species (Scientific)`)){
  if(world$count21[i] %in% 1 | world$count22[i] %in% 1 | world$count23[i] %in% 1 |
     world$count24[i] %in% 1 | world$count25[i] %in% 1 | world$count26[i] %in% 1) {
    world$count21_26[i] = 1}
}
y2021=length(na.omit(world$count21))
y2022=length(na.omit(world$count22))
y2023=length(na.omit(world$count23))
y2024=length(na.omit(world$count24))
y2025=length(na.omit(world$count25))
y2026=length(na.omit(world$count26))
y21_26=length(na.omit(world$count21_26))
x1=ggplot()+
  aes(factor(c(2021,2022,2023,2024,2025,2026, "2021 - \n2026"),levels=c(2021,2022,2023,2024,2025,2026, "2021 - \n2026")),
      c(y2021,y2022,y2023,y2024, y2025,y2026, y21_26))+
  geom_col(fill = "lightyellow", colour = 'black', width = 0.5)+
  geom_label(label=c(y2021,y2022,y2023,y2024, y2025,y2026, y21_26),size=2)+
  # geom_line(aes(c(2021,2022,2023,2024),rowMeans(x = nb_sp[4,])),
  #           colour = 'red')+
  scale_y_continuous(breaks = seq(0,10000, 1000),
                     labels = label_number(accuracy = 1))+
  # scale_x_continuous(breaks=c(2021:2026))+
  labs(x="Years",
       y="Species count",
       title = "Species count 2021-2026\n #BirdsSeenIn challenge")+
  theme_classic()
ggsave(plot = x1,
       filename = paste0("Tops/A4_World_Number_species_2021-2026_",Sys.Date(),".png"),
       path = "./",
       width = 4,
       height = 5)

# Country evolution graphs ----

Y2021=rep(NA,245)
Y2022=rep(NA,245)
Y2023=rep(NA,245)
Y2024=rep(NA,245)
Y2025=rep(NA,245)
Y2026=rep(NA,245)
evol_sp=data.frame(Y2021,Y2022,Y2023,Y2024,Y2025,Y2026)
for(i in 3:(length(world)-7)){
  evol_sp$Y2021[i-2]=length(grep("^21",world[[i]]))
  evol_sp$Y2022[i-2]=evol_sp$Y2021[i-2]+length(grep("^22",world[[i]]))
  evol_sp$Y2023[i-2]=evol_sp$Y2022[i-2]+length(grep("^23",world[[i]]))
  evol_sp$Y2024[i-2]=evol_sp$Y2023[i-2]+length(grep("^24",world[[i]]))
  evol_sp$Y2025[i-2]=evol_sp$Y2024[i-2]+length(grep("^25",world[[i]]))
  evol_sp$Y2026[i-2]=evol_sp$Y2025[i-2]+length(grep("^26",world[[i]]))
}
rownames(evol_sp)=names(world)[3:247]
evol_sp=t(evol_sp)
evol_sp=as.data.frame(evol_sp)
for (i in 1:length(evol_sp)){
  x2=ggplot(evol_sp)+
    aes(c(2021,2022,2023,2024,2025,2026),evol_sp[[i]])+
    geom_point()+
    geom_label(aes(label = evol_sp[[i]]),size = 2, nudge_y = max(evol_sp[[i]])/15,
               nudge_x = -0.1)+
    geom_line()+
    geom_line(aes(c(2021,2022,2023,2024,2025,2026),rowMeans(x = evol_sp[4,])),
              colour = 'red',linetype = "dashed")+
    scale_y_continuous(breaks = seq(0,1000,20),
                       labels = label_number(accuracy = 1,))+
    labs(x="Years",
         y="Cumulative species tally\n #BirdsSeenIn challenge",
         title = names(evol_sp[i]))+
    theme_classic()
  ggsave(plot = x2, filename = paste0("",names(evol_sp[i]),"_cumulative_nb_species_",Sys.Date(),".png"), path = "Evol country")
}
graph_files = list.files("~/Ornitho/BirdsSeenIn2026 challenge/Evol country/", full.names = T)
drive_files_graph=drive_ls(as_dribble("https://drive.google.com/drive/folders/1vQB_krcGVuFpKjEx2HBIPpBUNBOFbxZB"))
2
drive_rm(drive_files_graph)
files= map(graph_files,
           ~drive_upload(.x,
                         path = as_dribble("https://drive.google.com/drive/folders/1vQB_krcGVuFpKjEx2HBIPpBUNBOFbxZB")))

# Upload files to googledrive ----

blank_files = list.files("~/Ornitho/BirdsSeenIn2026 challenge/Country lists/", full.names = T)
blank_files = blank_files[c(grep("0[0-9]_Blanks_",blank_files))]
top_files = list.files("~/Ornitho/BirdsSeenIn2026 challenge/Tops/", full.names = T)
top_files = top_files[grep(Sys.Date(),top_files)]
blank_files = c(blank_files,top_files)
drive_files=drive_ls(as_dribble("https://drive.google.com/drive/folders/1bW3nqESeQGLqOZYdp3BoNdDn98MZfa5C"))
drive_files=drive_files[order(drive_files$name),]
drive_files=drive_files$name[c(grep("^0[0-9]_",drive_files$name))]
# drive_files=drive_files[-1]
drive_rm(drive_files)
files= map(blank_files,
           ~drive_upload(.x,
                         path = as_dribble("https://drive.google.com/drive/folders/1bW3nqESeQGLqOZYdp3BoNdDn98MZfa5C")))

# # Number species in 2026 ----
#
nsp=world[,-c(1,2)]

nsp$snp21_6=NA
nsp$snp26=NA

pb2 <- txtProgressBar(min = 0,      # Minimum value of the progress bar
                      max = length(nsp$Kenya),  # Maximum value of the progress bar
                      style = 3,    # Progress bar style (also available style = 1 and style = 2)
                      width = 50,   # Progress bar width. Defaults to getOption("width")
                      char = "=")

for(i in 1:length(nsp$Kenya)){

  if(TRUE %in% (grepl("26",as.matrix(nsp)[i,]))){
    nsp$snp26[i]=TRUE
  }

  if(TRUE %in% (grepl("2[0-9]", as.matrix(nsp)[i,]))){
    nsp$snp21_6[i]=TRUE
  }
  else{
    next
  }

  setTxtProgressBar(pb2, i)

}

tally_world$`Total 2026`[month(Sys.Date())+1]=as.numeric(table(nsp$snp26))
tally_world$`Total 2021-2026`[month(Sys.Date())+1]=as.numeric(table(nsp$snp21_6))


writexl::write_xlsx(tally_world, path = paste("Tally_world_",Sys.Date(),".xlsx", sep = ''))

# Most observed species ----

# pb3 <- txtProgressBar(min = 0,      # Minimum value of the progress bar
#                       max = length(world$`Species (Scientific)`),  # Maximum value of the progress bar
#                       style = 3,    # Progress bar style (also available style = 1 and style = 2)
#                       width = 50,   # Progress bar width. Defaults to getOption("width")
#                       char = "=")
# 
# world$sum21_26=NA
# world$sum21=NA
# world$sum22=NA
# world$sum23=NA
# world$sum24=NA
# world$sum25=NA
# world$sum26=NA
# 
# for (i in 1:length(world$`Species (Scientific)`)){
# 
#   world$sum21_26[i]=length(which(is.na(as.matrix(world[i,-c(1,2)])) == F))
# 
# stop()
# 
#   world$sum21[i]=length(which(as.matrix(world[i,grep("21",world[i,-c(1,2)]))))
# 
#   world$sum22[i]=length(which(as.matrix(world[i,-c(1,2)]) %in% c("22","21_22",
#                                                                  "22_23","22_24","21_22_23","21_22_24","22_23_24","21_22_23_24")))
# 
#   world$sum23[i]=length(which(as.matrix(world[i,-c(1,2)]) %in% c("23","21_23",
#                                                                  "22_23","23_24","21_22_23","21_23_24","22_23_24","21_22_23_24")))
# 
#   world$sum24[i]=length(which(as.matrix(world[i,-c(1,2)]) %in% c("24","21_24",
#                                                                  "22_24","23_24","21_22_24","21_23_24","22_23_24",
#                                                                  "21_22_23_24")))
#   world$sum25[i]=length(which(as.matrix(world[i,-c(1,2)]) %in% c("25","21_25",
#                                                                  "22_25","23_25","24_25","21_22_25","21_23_25","21_24_25",
#                                       "22_23_25","22_24_25","23_24_25","22_23_24_25","21_22_24_25",
#                                       "21_22_23_25","21_23_24_25","21_22_23_24_25")))
#   world$sum25[i]=length(which(as.matrix(world[i,-c(1,2)]) %in% comb_year[grep("26",comb_year)]))
# 
#   setTxtProgressBar(pb3, i)
# 
# }
# 
# world$`Species (Scientific)`[which(world$sum21_26 %in% max(world$sum21_26))]
# max(world$sum21_26)
# world$`Species (Scientific)`[which(world$sum25 %in% max(world$sum26))]
# max(world$sum26)
# 
