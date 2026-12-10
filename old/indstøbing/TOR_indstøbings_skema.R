library(pacman)
p_load(RODBC, data.table, openxlsx)

wd <- "//ait-pdfs.win.dtu.dk/Qdrev/aqua/20-forskning/15-otolithlab/Aquadots images and data/Cod/"

#wd <- "Q:/20-forskning/20-dfad/users/jostou/home/FishLineRapporter/indstøbing/"
wd2 <- "Q:/20-forskning/20-dfad/users/jostou/home/FishLineRapporter/indstøbing/"

#readme file to be attached
readme <- read.xlsx(paste0(wd2, "readMe.xlsx"), skipEmptyRows=FALSE)

yrs <- c(year(Sys.Date()))
species <- c("TOR")
areas <- c(20, 21, 22, 23, 24)
cruise <- c("IN-HIRT", "IN-LYNG", 
            "SEAS", "MON", 
            "KASU-1", "KASU-2", 
            "TUNGER",  "Tunger", 
            "Torsk", "TORSK")

#get data 
channel <- odbcConnect("FishLineDW")
oplysninger <- sqlQuery(channel, paste("SELECT 
       [speciesCode]
      ,[year]
      ,[cruise]
      ,[trip]
      ,[station]
      ,[dfuArea]
      ,[sizeSortingEU] AS sortering
      ,[sizeSortingDFU] AS opdeling
      ,[speciesList_sexCode] AS kønsOpdeling
      ,[individNum]
      ,[length]
      ,[animalId]
  FROM     [FishLineDW].[dbo].[Age]
  WHERE    (speciesCode IN ('", paste(species,collapse = "','"),"')) AND 
   	       (dfuArea IN ('", paste(areas,collapse = "','"),"')) AND 
           (year IN ('", paste(yrs,collapse = "','"),"')) AND
           (cruise IN ('", paste(cruise,collapse = "','"),"')) AND
           (individNum > 0)
  ORDER BY dateGearStart
          ", sep = ""))

close(channel)

for (yr in yrs) {
  
  opl <- oplysninger[oplysninger$year == yr, ]
  
  if (! file.exists(paste0(wd, yr, "/Data/Blok data  -  TORSK ", yr, ".xlsx"))) {
    
    opl$block = ""
    opl$strip = ""
    opl$position = ""
    opl$totalNum = ""
    opl$foto = ""
    
    out <- opl
    
  } else {
    
    #copy to be sure no data is lost
    file.copy(paste0(wd, yr, "/Data/Blok data  -  TORSK ", yr, ".xlsx"), 
              paste0(wd2, "history/Blok data  -  TORSK ", yr, "_", format(Sys.time(), "%y%m%d"), ".xlsx"),
              overwrite = T)
              
    block <- read.xlsx(paste0(wd, yr, "/Data/Blok data  -  TORSK ", yr, ".xlsx"))
    
    #add all new data, and patch any manually inputted data
    out <- merge(block[, c("year", "cruise", "trip", "station", 
                      "sortering", "opdeling", "kønsOpdeling", "individNum", 
                     "block", "strip", "position", "totalNum", "foto")],
                   opl, 
                   by = c("year", "cruise", "trip", "station", 
                      "opdeling", "sortering", "kønsOpdeling", "individNum"),
          all.x = T, all.y = T)
    
    #arrange columns to proper order
    out <- out[, names(block)]
    
  }
  
  #sort data to proper order
  out <- out[order(out$year, out$cruise, out$trip,
                   out$station, out$sortering, 
                   out$opdeling, out$individNum), ]
  
  OUT <- createWorkbook()
  addWorksheet(OUT, "Indstøbningsdata")
  addWorksheet(OUT, "readme")
  writeData(OUT, sheet = "Indstøbningsdata", x = out)
  writeData(OUT, sheet = "readme", x = readme)
  
  addFilter(OUT, sheet = "Indstøbningsdata", row = 1, cols = 1:ncol(out))
  freezePane(OUT, sheet = "Indstøbningsdata" , 
             firstRow = TRUE, firstCol = FALSE) # freeze first row
  
  higlight = createStyle(fgFill = "#D3D3D3") #textDecoration = c("bold"),
  addStyle(OUT, sheet = "Indstøbningsdata",
           cols = which(names(out) %in% c("year", "cruise", "trip", "station", 
                                          "opdeling", "sortering", 
                                          "kønsOpdeling", "individNum")), 
           rows = 1:(nrow(out)+1),
           style = higlight,
           
           gridExpand = TRUE
  )
  
  saveWorkbook(OUT, paste0(wd, yr, "/Data/Blok data  -  TORSK ", yr, ".xlsx"), 
               overwrite = T)
  
  
}





