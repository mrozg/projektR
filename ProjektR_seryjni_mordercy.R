library(writexl)
library(stringi)
setwd("C:/Users/malgo/Documents/studia/2 sem/R/projekt")
# wczytujemy dane i laczymy w jedna tabele
tab1 <- read.csv("5_to_14_victim_count.csv")
tab2 <- read.csv("15_to_30_victim_count.csv")
tab3 <- read.csv("Highest_victim_count.csv")
tab4 <- read.csv("Lessthan_5_victim_count.csv")
tabela <- rbind(tab1, tab2, tab3, tab4)
wszyscy <- tabela # kopia dla Davida
# usuwamy "-" (to co nie jest liczba) i wszystko po nim i "+" zeby nie dawalo NA
tabela$Proven.victims <- gsub("[^0-9].*", "", tabela$Proven.victims)
tabela$Proven.victims <- gsub("\\+", "", tabela$Proven.victims)
# zmieniamy proven.victims na liczby i sortujemy wedlug najwiekszej ilosci
tabela$Proven.victims <- as.numeric(tabela$Proven.victims)
tabela <- tabela[order(-tabela$Proven.victims),]
polska <- tabela[(tabela$Country == "Poland"),] # polacy rodacy (nie postarali sie)
# robimy data frame dla motywu, kto popelnil to przestepstwo - 1 i dajemy sume na koniec
# grepl - text mining z notes, trzeba dac rozne slowka zeby wyszukalo i \\b zeby bralo tylko dane slowo, od razu z nazwa kolumny
tabela_motive <- data.frame(Name = tabela$Name,
                            Rape = as.numeric(grepl("\\brape\\b|sexual assault|sexually abused|\\brapist\\b|\\braped\\b|\\braping\\b", tabela$Notes, ignore.case = T)),
                            Robbery = as.numeric(grepl("robber|steal|theft|robbing", tabela$Notes, ignore.case = T)),
                            Kidnaping = as.numeric(grepl("kidnap|abduct|kidnaping", tabela$Notes, ignore.case = T)),
                            Cannibalizm = as.numeric(grepl("cannibal|cannibalizm|consume|consuming", tabela$Notes, ignore.case = T)),
                            Arson = as.numeric(grepl("arson|arsonist|fire", tabela$Notes, ignore.case = T)),
                            Necrophilia = as.numeric(grepl("necrophil|necrophiliac|necrophilia|necrophilic", tabela$Notes, ignore.case = T)),
                            Pedophila = as.numeric(grepl("pedophil|pedophilia|pedophile", tabela$Notes, ignore.case = T)),
                            Murder = as.numeric(grepl("murder|murdered|murdering|murderer", tabela$Notes, ignore.case = T)),
                            Women = as.numeric(grepl("\\bwoman\\b|\\bwomen\\b|\\bfemale\\b", tabela$Notes, ignore.case = T)),
                            Men = as.numeric(grepl("\\bman\\b|\\bmen\\b|\\bmale\\b", tabela$Notes, ignore.case = T)),
                            Child = as.numeric(grepl("child|children|\\bboy\\b|girl|minor", tabela$Notes, ignore.case = T)),
                            Homeless = as.numeric(grepl("homeless", tabela$Notes, ignore.case = T)))
suma <- aggregate(tabela_motive[ , -1], by=list(Name=rep("SUM", nrow(tabela_motive))), sum)
tabela_motive <- rbind(tabela_motive, suma)
# plik wyjsciowy
write_xlsx(tabela_motive, "motywy.xlsx")
# wykresik
png("wykres_motywy.png", width=800, height=600)
par(mar = c(6, 4, 4, 2)) # zmieniamy margines zeby nie ucinalo
barplot(as.matrix(suma[ , -1]), col="darkred", main="Najczęstsze motywy i ofiary", las=2)
dev.off()
# gdzie grasowalo najwiecej pojebow - bierzemy pod uwage tylko glowny kraj (pierwszy)
# czyli trzeba zamienic nazwy gsub (zeby nie zostalo samo np United), wywalic spacje i co po niej, usunac _
tabela_geo <- tabela
tabela_geo$Country <- gsub("United Kingdom", "United_Kingdom", tabela_geo$Country)
tabela_geo$Country <- gsub("United States", "United_States", tabela_geo$Country)
tabela_geo$Country <- gsub("New Zealand", "New_Zealand", tabela_geo$Country)
tabela_geo$Country <- gsub("Allied-occupied Germany", "Germany", tabela_geo$Country)
tabela_geo$Country <- gsub("Soviet Union", "Soviet_Union", tabela_geo$Country)
tabela_geo$Country <- gsub("South Africa", "South_Africa", tabela_geo$Country)
tabela_geo$Country <- gsub("Kingdom of Romania", "Romania", tabela_geo$Country)
tabela_geo$Country <- gsub("Ottoman Empire", "Ottoman_Empire", tabela_geo$Country)
tabela_geo$Country <- gsub("South Korea", "South_Korea", tabela_geo$Country)
tabela_geo$Country <- gsub("West Germany", "Germany", tabela_geo$Country)
tabela_geo$Country <- gsub("East Germany", "Germany", tabela_geo$Country)
tabela_geo$Country <- gsub("German Empire", "Germany", tabela_geo$Country)
tabela_geo$Country <- sub("\\s.*", "\\1", tabela_geo$Country)
tabela_geo$Country <- gsub("_", " ", tabela_geo$Country)
# robimy z tego tabele dla top 10: kraj, ile pojebow (malejaco)
tabela_geo <- aggregate(tabela_geo$Name~tabela_geo$Country, data = tabela_geo, FUN = length)
colnames(tabela_geo) <- c("Country", "Number of serial killers")
tabela_geo <- tabela_geo[order(-tabela_geo$`Number of serial killers`),]
top10_kraje <- head(tabela_geo, 10)
# plik wyjsciowy
write_xlsx(tabela_geo, "geografia.xlsx")
#wykresik
png("wykres_geografia.png", width=800, height=600)
par(mar = c(7.5, 4, 4, 2)) # znowu zmiana marginesu
barplot(top10_kraje$`Number of serial killers`, names.arg=top10_kraje$Country,
        las=2, main="Geograficzna dystrybucja sprawców (Top 10 państw)", col="steelblue")
dev.off()

wszyscy$ofiary <- as.numeric(stri_extract_first_regex(wszyscy$Proven.victims, "[0-9]+"))
mordercy_liczby <- wszyscy[!is.na(wszyscy$ofiary), ]
top_mordercy <- mordercy_liczby[order(mordercy_liczby$ofiary, decreasing = TRUE), ]
top10_nazwisk <- head(top_mordercy[, c("Name", "Country", "ofiary")], 10)
# plik
write_xlsx(top10_nazwisk, "Top_10_Mordercow.xlsx")
# wykres
png("Wykres_Top10_Mordercow.png", width = 800, height = 600)
par(mar = c(12, 5, 4, 2))
barplot(top10_nazwisk$ofiary,
        names.arg = top10_nazwisk$Name,
        las = 2, col = "red",
        main = "Top 10 morderców z największą liczbą udowodnionch zabójstw",
        ylab = "Liczba wykazanych ofiar")
dev.off()
# mistrzowie w uciekaniu przed sprawiedliwoscia
wszyscy$Pierwszy_rok <- as.numeric(stri_extract_first_regex(wszyscy$Years.active, "[0-9]{4}"))
wszyscy$Ostatni_rok <- as.numeric(stri_extract_last_regex(wszyscy$Years.active, "[0-9]{4}"))
wszyscy$Lata_Bez_Kary <- wszyscy$Ostatni_rok - wszyscy$Pierwszy_rok + 1
czas <- wszyscy[!is.na(wszyscy$Lata_Bez_Kary), ]
rekordzisci <- czas[order(czas$Lata_Bez_Kary, decreasing = TRUE), ]
bezkarni <- head(rekordzisci[, c("Name", "Pierwszy_rok", "Ostatni_rok", "Lata_Bez_Kary")], 10)
# plik
write_xlsx(bezkarni, "Najdluzsza_kariera.xlsx")
# wykres
png("Wykres_Bezkarni.png", width = 800, height = 600)
par(mar = c(5, 12, 4, 2))
barplot(bezkarni$Lata_Bez_Kary,
        names.arg = bezkarni$Name,
        horiz = TRUE,
        las = 1, col = "navy",
        main = "Najdłuższe kariery",
        xlab = "Lata bezkarności")
dev.off()