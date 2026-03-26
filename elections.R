### Scrapping des resultats electoraux

anyLib::anyLib(c("data.table","ggplot2","httr","xml2","purrr","tibble","stringr","sf","ggspatial","apercu"))

url <- "https://brest.fr/brest-ville-et-metropole/la-ville-de-brest/les-resultats-electoraux"

page <- read_html(url)




# https://brest.fr/sites/default/files/medias/elections/2026-municipales/1er_tour/HTML/xml/RESULT_064_001_001_004.xml?d=1774339911971

ids<-sprintf("%03d", 1:105)
urls<-paste0("https://brest.fr/sites/default/files/medias/elections/2026-municipales/1er_tour/HTML/xml/RESULT_064_001_001_",
  ids,".xml?d=1774339911971")

urls[1]

list_results<-list()
for(bureau in urls){
  res <- GET(bureau)
  xml <- read_xml(content(res, "text"))
  content(res)
  
  candidats <- xml_find_all(xml, ".//candidat")
  
  df <- map_df(candidats, function(c) {
    tibble(
      nomination = xml_text(xml_find_first(c, ".//nomination")),
      votes = as.numeric(xml_text(xml_find_first(c, ".//votes"))),
      pourcentage = xml_text(xml_find_first(c, ".//pourcentage"))
    )
  })
  df$pourcentage <- str_replace(df$pourcentage,",",".")
  df$pourcentage <- str_replace(df$pourcentage,"%","")
  df$pourcentage <- as.numeric(df$pourcentage)
  
  list_results[[xml_text(xml_find_first(xml, ".//numero"))]]<-df
}

list_results

victoire_1<-data.frame(bureau= numeric(),
                       victoire=character(),
                       total_gauche=numeric(),
                       score_cuillandre1=numeric(),
                       score_baudoint1=numeric(),
                       score_roudaut1=numeric())

for(i in names(list_results)){
  print(i)
  bur<-list_results[[i]]
  gagnant<-bur[which.max(bur$pourcentage),"nomination"]
  victoire_1[i,"bureau"]<-i
  victoire_1[i,"victoire"]<-gagnant
  victoire_1[i,"score_cuillandre1"]<-bur[bur$nomination=="Liste François CUILLANDRE","pourcentage"]
  victoire_1[i,"score_baudoint1"]<-bur[bur$nomination=="Liste Cécile BEAUDOUIN","pourcentage"]
  victoire_1[i,"score_roudaut1"]<-bur[bur$nomination=="Liste Stéphane ROUDAUT","pourcentage"]
  
  victoire_1
  
  ls_gauche<-c("Liste Cécile BEAUDOUIN","Liste Stéphane ROUDAUT")
  victoire_1[i,"total_gauche"]<-sum(bur[bur$nomination%in%ls_gauche,"pourcentage"])
  
  
  
  
}
victoire_1$bureau<-as.numeric(victoire_1$bureau)

map<-st_read("../LIM_ADM_BureauxVotePrj_s/LIM_ADM_BureauxVotePrj_s.shp")
map<-map[order(map$BVOTE),]
map_vic<-cbind(map,victoire_1)


ggplot(map_vic,aes(fill=total_gauche))+
  annotation_map_tile(type = "osm",zoom=14)+
  geom_sf(alpha=0.3)+
  theme_minimal()+
  scale_fill_gradient2(midpoint=45, low="blue", mid="white",
                        high="red", space ="Lab" )
  

#### deuxieme tour
# https://brest.fr/sites/default/files/medias/elections/2026-municipales/2nd_tour/HTML/xml/RESULT_065_001_001_TOTAL.xml?d=1774351717535

ids<-sprintf("%03d", 1:105)
urls<-paste0("https://brest.fr/sites/default/files/medias/elections/2026-municipales/2nd_tour/HTML/xml/RESULT_065_001_001_",ids,".xml?d=1774352742396")



urls[2]

list_results<-list()
for(bureau in urls){
  res <- GET(bureau)
  xml <- read_xml(content(res, "text"))
  content(res)
  
  candidats <- xml_find_all(xml, ".//candidat")
  
  df <- map_df(candidats, function(c) {
    tibble(
      nomination = xml_text(xml_find_first(c, ".//nomination")),
      votes = as.numeric(xml_text(xml_find_first(c, ".//votes"))),
      pourcentage = xml_text(xml_find_first(c, ".//pourcentage"))
    )
  })
  df$pourcentage <- str_replace(df$pourcentage,",",".")
  df$pourcentage <- str_replace(df$pourcentage,"%","")
  df$pourcentage <- as.numeric(df$pourcentage)
  
  list_results[[xml_text(xml_find_first(xml, ".//numero"))]]<-df
}


victoire_2<-data.frame(bureau= numeric(),
                       victoire=character(),
                       score_cuillandre2=numeric(),
                       score_roudaut2=numeric())

for(i in names(list_results)){
  print(i)
  bur<-list_results[[i]]
  gagnant<-bur[which.max(bur$pourcentage),"nomination"]
  victoire_2[i,"bureau"]<-i
  victoire_2[i,"victoire"]<-gagnant
  victoire_2[i,"score_cuillandre2"]<-bur[bur$nomination=="Liste François CUILLANDRE","pourcentage"]
  victoire_2[i,"score_roudaut2"]<-bur[bur$nomination=="Liste Stéphane ROUDAUT","pourcentage"]
}

victoire_2$bureau<-as.numeric(victoire_1$bureau)

map<-st_read("../LIM_ADM_BureauxVotePrj_s/LIM_ADM_BureauxVotePrj_s.shp")
map<-map[order(map$BVOTE),]
map_vic2<-cbind(map,victoire_2)


ggplot(map_vic2,aes(fill=victoire))+
  annotation_map_tile(type = "osm",zoom=14)+
  geom_sf(alpha=0.3)+
  theme_minimal()

ap(map_vic2)


map_vic3<-cbind(map_vic,map_vic2)
map_vic3<-map_vic3[!duplicated(as.list(map_vic3))]

ggplot(map)

colnames(map_vic3)
ggplot(data=map_vic3,aes(x=score_baudoint1,y=score_cuillandre2,color=victoire))+geom_point()
ggplot(data=map_vic3,aes(x=score_cuillandre1,y=score_cuillandre2,color=victoire))+geom_point()
ggplot(data=map_vic3,aes(x=score_baudoint1,y=score_cuillandre1,color=victoire))+geom_point()

df<-st_drop_geometry(map_vic3)
model<-lm(score_cuillandre2~score_cuillandre1+score_baudoint1+score_roudaut1,data=df)
summary(model)


