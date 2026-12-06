library(readxl)

data = read_excel("/mnt/Aba J Vial Thaw/AbaJ Inoc Expansion LSCC Flasks1.xlsx")


# remove the first 9 rows, as these are excluded in the original JMP file
data = data[-c(1:9),]

colnames(data)

