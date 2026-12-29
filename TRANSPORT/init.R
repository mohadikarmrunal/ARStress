rm(list = ls())

pc.wd = "H:\\TUM-PC\\Dokumente\\DATA\\01 AR Stress\\Study1"

# working on PC
if(dir.exists(file.path(pc.wd, "."))){
    setwd(pc.wd)
    github.dir = "Q:\\Research\\Data\\37_AR Stress\\STUDIES"
    artwork.dir = paste(github.dir,"\\01 Latex\\Figures\\",sep="")
    models.dir = "Q:\\Research\\Data\\37_AR Stress\\STUDIES"
} 
