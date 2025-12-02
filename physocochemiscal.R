physicochemiscal <- read.delim("C:/Users/thuhu/OneDrive - Ökológiai Kutatóközpont/Projects/2022_Mypond/Manuscript/physicochemiscal.txt")

str(physicochemiscal)
physicochemiscal$ID <- as.factor(physicochemiscal$Code)
physicochemiscal$Type <- as.factor(physicochemiscal$Type)

for (colname in colnames(physicochemiscal[,3:ncol(physicochemiscal)])){
  physicochemiscal[[colname]] <- as.numeric(physicochemiscal[[colname]])}

