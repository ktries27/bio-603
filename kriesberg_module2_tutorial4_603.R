#module 2 tutorial 4
#katie riesberg
#BIOL 603
#dr. hannah m. carroll
#2026-12-02

library(dplyr)
library(ggplot2)

clumped<- read.csv("data/clumpeddata2.csv")
#loads in clumpeddata2 csv file

unique(clumped$Sample_Name)
#pulls every unique character string within the specified sample name column

# "Carmel Chalk"          "Caramel Chalk"         "Carmel Chark"         
# [4] "Charmel Chalk"         "carmel chalk"          "Veinstrom"            
# [7] "CARMEL CHALK"          "Carmel chalk"          "Carrera Marble"       
# [10] "Carrara Marble"        "Carmel Marble"         "Carrara Marble - UCLA"
# [13] "CM Tile"               "CM TIle"               "CMTile"               
# [16] "VeinStrom"             "cm tile"               "CM TILE"              
# [19] "ETH-1"                 "ETH2-3"                "ETH-1-4"              
# [22] ""                      "ETH-1-5"               "ETH 1-5"              
# [25] "Eth-2-2"               "ETH 2-3"               "ETH-2-3"              
# [28] "ETH-2-4"               "ETH 2-4"               "17 C8 ETH-3"          
# [31] "42 ETH-3 C1"           "ETH-3"                 "ETH 3-3"              
# [34] "ETH-3-3"               "ETH3-3"                "ETH3-4"               
# [37] "ETH-3-4"               "ETH-4-2"               "ETH-4"                
# [40] "ETH 4-2"               "ETH-4-4"               "ETH-4-3"              
# [43] "49 ETH-4"              "3 ETH-4"               "24 ETH-4"             
# [46] "TV03"                  "TVO3"                  "28 TV03"              
# [49] "TOV3"                  "46 Veinstrom A8"       "VeinStrom-01"         
# [52] "Vein strom UCLA-1"     "Vienstrom UCLA-1"      "ETH-2"                
# [55] "Carrmel Chalk"         "Cararra"               "Cararra Marble"       
# [58] "CM-Tile"               "CMtile"                "ETH-1-1"              
# [61] "ETH-1-1-"              "ETH-1-3"               "ETH-2-1-"             
# [64] "ETH-2-2"               "ETH-4-2-"              "IAEA-C1"              
# [67] "IAEA-C2"               "MERCK"                 "Merck"                
# [70] "VeinSrom"              "43 Carmel Chalk"       "46 Carmel Chalk"      
# [73] "32 Carmel Chalk"       "38 Carmel Chalk"       "carrara marble"       
# [76] "24 Carrara Marble"     "43 Carrara Marble"     "43 Carrera Marble"    
# [79] "12 Carrera Marble"     "Carrara"               "32 ETH-1"             
# [82] "38 ETH-1"              "2 ETH-1"               "3 ETH.1"              
# [85] "7 ETH-1"               "ETH-1-"                "33 ETH-2"             
# [88] "8 ETH-2"               "1 ETH-2"               "30 ETH-2"             
# [91] "ETH-2-"                "ETH-4-"                "32 ETH-3"             
# [94] "13 ETH-3"              "ETH-3-"                "47 ETH-4"             
# [97] "35 ETH-4"              "31 ETH-4"              "22 ETH-4"             
# [100] "41 ETH-4"              "23 ETH-4"              "10 ETH-4"             
# [103] "48 ETH-4"              "42 ETH-4"              "ETH-4-4-"             
# [106] "ETH4-2"                "37 TVO3"               "33 TV03"              
# [109] "2 TV03"                "8 TV03"                "42 TV03"              
# [112] "36 TV03"               "40 TV03"               "35 TV03"              
# [115] "49 TV03"               "50 TV03"               "44 Veinstrom"         
# [118] "20 Veinstrom"          "17 Veinstrom"          "3 Vein Strom"         
# [121] "8 Veinstrom"           "9 Veinstrom"           "Veinstrom-01"         
# [124] "21 Veinstrom"          "22 Veinstrom"          "40 Veinstrom"         
# [127] "11 Veinstrom" 

clumped%>%
  group_by(Sample_Name)%>%
  tally()%>%
  summarize(total=sum(n))
#creates a tibble with the sample name column and tallies the unique character strings and then sums the total unique character strings. there are 477 unique character strings in the sample name column . 

# A tibble: 1 × 1
# total
#   <int>
# 1   477

unique(clumped$Easotope_Name)
#identify unique character strings in easotope data

#[1] "Carmel Chalk"   "Carrara Marble" "CMTile"         "ETH-1-1"       
# [5] "ETH-1-3"        "ETH-1-4"        "ETH-1-5"        "ETH-2-2"       
# [9] "ETH-2-3"        "ETH-2-4"        "ETH-3-1"        "ETH-3-3"       
# [13] "ETH-3-4"        "ETH-4-2"        "ETH-4-1"        "ETH-4-3"       
# [17] "ETH-4-4"        "TV03"           "Veinstrom"      "ETH-2-1"       
# [21] "IAEA-C1"        "IAEA-C2"        "MERCK"         

grepl(pattern="ETH-1", x=clumped$Sample_Name, ignore.case=TRUE)
#runs a pattern matching function going through sample name column for any character strings that may closely match "ETH-1" character string, ignoring case and returns TRUE or FALSE as output in the console

grepl(pattern = "ETH-2", x=clumped$Sample_Name, ignore.case = TRUE)
# [1] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [15] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [29] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [43] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [57] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [71] FALSE FALSE  TRUE FALSE FALSE FALSE  TRUE  TRUE  TRUE  TRUE  TRUE FALSE  TRUE  TRUE
# [85]  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE FALSE  TRUE FALSE  TRUE  TRUE
# [99]  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [113] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [127] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [141] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [155] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [169] FALSE FALSE FALSE FALSE FALSE FALSE FALSE  TRUE  TRUE FALSE FALSE FALSE FALSE FALSE
# [183] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [197] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [211] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [225] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [239] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE  TRUE  TRUE  TRUE
# [253]  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE
# [267]  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [281] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [295] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [309] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [323] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [337] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [351] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [365] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [379] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [393] FALSE FALSE FALSE FALSE FALSE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE
# [407]  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE  TRUE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [421] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [435] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [449] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [463] FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE FALSE
# [477] FALSE

clumped_grepl_eth1<- data.frame(Name = clumped$Sample_Name,
           Match = grepl(pattern="ETH-1",x=clumped$Sample_Name, ignore.case = TRUE))
#creates a new data frame with only the output from the grepl function

clumped_grepl_eth2<- data.frame(Name=clumped$Sample_Name,
                                Match= grepl(pattern="ETH-2", x=clumped$Sample_Name,ignore.case = TRUE))
#creates a new data frame with only the output from the grepl function for character strings similar to ETH-2

pattern_eth1<- grepl(pattern = "ETH-1",x=clumped$Sample_Name, ignore.case=TRUE)
#creates a logical values table for character strings that are not similar to ETH-1 to be FALSE and character string similar to ETH-1 to be recorded as TRUE

ifelse(pattern_eth1 == TRUE, "ETH-1", NA)
#takes the logical values table containing TRUE and FALSE values, TRUE values become ETH-1 and FALSE values become NA. 

# 1] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [11] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [21] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [31] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [41] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [51] NA      NA      "ETH-1" NA      "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1"
# [61] NA      "ETH-1" NA      "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1"
# [71] "ETH-1" "ETH-1" NA      NA      NA      NA      NA      NA      NA      NA     
# [81] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [91] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [101] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [111] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [121] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [131] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [141] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [151] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [161] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [171] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [181] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [191] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [201] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [211] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [221] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [231] "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1"
# [241] "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" NA     
# [251] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [261] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [271] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [281] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [291] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [301] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [311] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [321] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [331] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [341] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [351] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [361] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [371] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [381] NA      NA      "ETH-1" "ETH-1" "ETH-1" NA      "ETH-1" "ETH-1" "ETH-1" "ETH-1"
# [391] "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" "ETH-1" NA      NA      NA     
# [401] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [411] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [421] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [431] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [441] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [451] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [461] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [471] NA      NA      NA      NA      NA      NA      NA     

pattern_eth2<-grepl(pattern = "ETH-2", x=clumped$Sample_Name, ignore.case = TRUE)
#creates logical values with TRUE meaning character string is similar to ETH-2 and FALSE means the character string is not similar to ETH-2
ifelse(pattern_eth2 == TRUE, "ETH-2",NA)
#takes the logical values table containing TRUE and FALSE values, TRUE values become ETH-2 and FALSE values become NA.

# [1] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [11] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [21] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [31] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [41] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [51] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [61] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [71] NA      NA      "ETH-2" NA      NA      NA      "ETH-2" "ETH-2" "ETH-2" "ETH-2"
# [81] "ETH-2" NA      "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2"
# [91] "ETH-2" "ETH-2" "ETH-2" NA      "ETH-2" NA      "ETH-2" "ETH-2" "ETH-2" "ETH-2"
# [101] "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" NA      NA      NA      NA      NA     
# [111] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [121] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [131] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [141] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [151] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [161] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [171] NA      NA      NA      NA      NA      "ETH-2" "ETH-2" NA      NA      NA     
# [181] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [191] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [201] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [211] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [221] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [231] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [241] NA      NA      NA      NA      NA      NA      NA      NA      NA      "ETH-2"
# [251] "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2"
# [261] "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2"
# [271] "ETH-2" "ETH-2" NA      NA      NA      NA      NA      NA      NA      NA     
# [281] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [291] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [301] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [311] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [321] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [331] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [341] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [351] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [361] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [371] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [381] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [391] NA      NA      NA      NA      NA      NA      NA      "ETH-2" "ETH-2" "ETH-2"
# [401] "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2" "ETH-2"
# [411] "ETH-2" "ETH-2" "ETH-2" NA      NA      NA      NA      NA      NA      NA     
# [421] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [431] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [441] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [451] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [461] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [471] NA      NA      NA      NA      NA      NA      NA     

pattern1<-grepl(pattern="ETH-1", x=clumped$Sample_Name,ignore.case = TRUE)
#creates logical values with TRUE meaning character string is similar to ETH-1 and FALSE means the character string is not similar to ETH-1

pattern2<-grepl(pattern="ETH-2", x=clumped$Sample_Name,ignore.case = TRUE)
#creates logical values with TRUE meaning character string is similar to ETH-2 and FALSE means the character string is not similar to ETH-2

ifelse(pattern1, "ETH-1",
       ifelse(pattern2,"ETH-2",NA))
#returns the logical values table containing TRUE and FALSE values, TRUE values that fit pattern1 and ETH-1 become ETH-1, if they are FALSE for pattern1 they are ran through pattern2, if the character string matches pattern2 and ETH-2 it becomes ETH-2. If after going through pattern1 and pattern2 and the value is still FALSE it becomes NA.

pattern3<-grepl(pattern="ETH-3",x=clumped$Sample_Name,ignore.case = TRUE)
#creates logical values with TRUE meaning character string is similar to ETH-3 and FALSE means the character string is not similar to ETH-3

pattern4<-grepl(pattern="ETH-4", x=clumped$Sample_Name,ignore.case = TRUE)
#creates logical values with TRUE meaning character string is similar to ETH-4 and FALSE means the character string is not similar to ETH-4

ifelse(pattern3,"ETH-3",
       ifelse(pattern4, "ETH-4",NA))
#returns the logical values table containing TRUE and FALSE values, TRUE values that fit pattern3 and ETH-3 become ETH-3, if they are FALSE for pattern3 they are ran through pattern4, if the character string matches pattern4 and ETH-4 it becomes ETH-4. If after going through pattern3 and pattern4 and the value is still FALSE it becomes NA.

# [1] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [11] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [21] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [31] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [41] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [51] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [61] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [71] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [81] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [91] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [101] NA      NA      NA      NA      NA      "ETH-3" "ETH-3" "ETH-3" "ETH-3" NA     
# [111] "ETH-3" "ETH-3" "ETH-3" "ETH-3" NA      "ETH-3" "ETH-3" "ETH-3" "ETH-3" NA     
# [121] "ETH-3" "ETH-3" NA      "ETH-4" "ETH-4" "ETH-4" NA      "ETH-4" "ETH-4" "ETH-4"
# [131] "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" NA      NA      NA     
# [141] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [151] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [161] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [171] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [181] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [191] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [201] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [211] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [221] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [231] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [241] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [251] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [261] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [271] NA      NA      "ETH-3" "ETH-3" "ETH-3" NA      NA      NA      "ETH-3" "ETH-3"
# [281] "ETH-3" "ETH-3" "ETH-3" "ETH-3" "ETH-3" "ETH-3" "ETH-3" "ETH-4" "ETH-4" "ETH-4"
# [291] "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4"
# [301] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [311] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [321] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [331] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [341] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [351] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [361] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [371] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [381] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [391] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [401] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [411] NA      NA      NA      "ETH-4" "ETH-3" "ETH-4" "ETH-3" "ETH-3" "ETH-3" "ETH-3"
# [421] "ETH-3" "ETH-3" "ETH-3" "ETH-3" "ETH-3" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4"
# [431] "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" "ETH-4" NA     
# [441] NA      "ETH-4" "ETH-4" "ETH-4" NA      NA      NA      NA      NA      NA     
# [451] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [461] NA      NA      NA      NA      NA      NA      NA      NA      NA      NA     
# [471] NA      NA      NA      NA      NA      NA      NA   

unique(clumped$Sample_Name[grepl(pattern="cm", x=clumped$Sample_Name,ignore.case = TRUE)])
#pulls all the character strings with a similar pattern of cm present within the character string to see the different spellings and combinations for CM Tile.

unique(clumped$Sample_Name[grepl(pattern="tv",x=clumped$Sample_Name, ignore.case=TRUE)])
#pulls all the character strings with a similar pattern of tv present within the character string to see the different spellings and combinations for TV03.

# "TV03"    "TVO3"    "28 TV03" "37 TVO3" "33 TV03" "2 TV03"  "8 TV03"  "42 TV03"
# [9] "36 TV03" "40 TV03" "35 TV03" "49 TV03" "50 TV03"

pattern5<-grepl(pattern="cm", x=clumped$Sample_Name,ignore.case = TRUE)
#creates logical values with TRUE meaning character string is similar to cm and FALSE means the character string is not similar to cm

clumped%>%
  select(Sample_Name)%>%
  mutate(
    New_Name = if_else(pattern5 == TRUE, "CM Tile", NA)
  )
#takes clumped data and selects sample name column, then mutate creates a new column called new name, where if the logical value in pattern5 is TRUE it is assigned CM Tile in the New Name column, if the logical value in pattern5 is FALSE it is assigned an NA value

unique(clumped$Sample_Name[grepl(pattern="carm", x=clumped$Sample_Name,ignore.case = TRUE)])
#pulls all the character strings with a similar pattern of carm present within the character string to see the different spellings and combinations for Carmel Chalk.

#first attempt
pattern2<-grepl(pattern="carm",x=clumped$Sample_Name,ignore.case = TRUE)
#creates logical values with TRUE meaning character string is similar to carm and FALSE means the character string is not similar to carm

clumped%>%
  select(Sample_Name)%>%
  mutate(
    New_Name = if_else(pattern2 == TRUE, "Carmel Chalk", NA)
  )
#takes clumped data and selects sample name column, then mutate creates a new column called new name, where if the logical value in pattern2 is TRUE it is assigned Carmel Chalk in the New Name column, if the logical value in pattern2 is FALSE it is assigned an NA value

#corrected attempt
pattern2<-grepl(pattern="lk",x=clumped$Sample_Name,ignore.case = TRUE)

clumped%>%
  select(Sample_Name)%>%
  mutate(New_Name = if_else(pattern2 == TRUE, "Carmel Chalk", NA))
#my first attempt was incorrect because it is important to determine the minimum number of characters that will get me as many instances as possible, without catching any other names. carm is more characters than lk, hence lk would be the preferred character string to search by 

pattern5<-grepl(pattern="cm",x=clumped$Sample_Name, ignore.case=TRUE)
pattern6<- grepl(pattern="ETH-4", x=clumped$Sample_Name, ignore.case = TRUE)

clumped%>%
  select(Sample_Name)%>%
  mutate(
    New_Name = if_else(
      pattern5 == TRUE, "CM-Tile",
      if_else(pattern6 == TRUE, "ETH-4",NA)
    )
  )

attach(clumped)

pattern1<-grepl(pattern="ETH-1", x=clumped$Sample_Name, ignore.case = TRUE)
pattern2<- grepl(pattern = "ETH-2", x=clumped$Sample_Name, ignore.case = TRUE)
pattern3<- grepl(pattern="ETH-3", x=clumped$Sample_Name, ignore.case = TRUE)
pattern4<- grepl(pattern= "ETH-4", x=clumped$Sample_Name, ignore.case = TRUE)
pattern5<- grepl(pattern="cm", x=clumped$Sample_Name, ignore.case = TRUE)
pattern6<- grepl(pattern="tv", x=clumped$Sample_Name, ignore.case = TRUE)
pattern7<- grepl(pattern="merck", x=clumped$Sample_Name, ignore.case = TRUE)
pattern8<- grepl(pattern="ble",x=clumped$Sample_Name, ignore.case = TRUE)
pattern9<- grepl(pattern="lk", x=clumped$Sample_Name, ignore.case = TRUE)
pattern10<- grepl(pattern="vein", x=clumped$Sample_Name, ignore.case = TRUE)
pattern11<- grepl(pattern="ETH 2", x=clumped$Sample_Name, ignore.case = TRUE)

clumped$New_Name <- ifelse(pattern1,"ETH-1",
                           ifelse(pattern2,"ETH-2",
                                  ifelse(pattern3, "ETH-3",
                                         ifelse(pattern4,"ETH-4",
                                                ifelse(pattern5,"CM Tile",
                                                       ifelse(pattern6,"TV03",
                                                              ifelse(pattern7,"MERCK",
                                                                     ifelse(pattern8, "Carrara Marble",
                                                                            ifelse(pattern9,"Carmel Chalk",
                                                                                   ifelse(pattern10, "Veinstrom",
                                                                                          ifelse(pattern11,"ETH-2",
                                                                                                 ifelse(grepl(pattern="ETH 3", x=clumped$Sample_Name, ignore.case = TRUE),"ETH-3",
                                                                                                        ifelse(grepl(pattern = "IAEA-C1", x=clumped$Sample_Name, ignore.case = TRUE),"IAEA-C1",
                                                                                                               ifelse(grepl(pattern = "IAEA-C2", x=clumped$Sample_Name, ignore.case = TRUE),"IAEA-C2",
                                                                                                                      ifelse(grepl(pattern = "rr", x=clumped$Sample_Name, ignore.case = TRUE),"Carrara Marble",
                                                                                                                             ifelse(grepl(pattern = "ETH1", x=clumped$Sample_Name, ignore.case = TRUE),"ETH-1",
                                                                                                                                    ifelse(grepl(pattern = "ETH.1", x=clumped$Sample_Name, ignore.case = TRUE), "ETH-1",
                                                                                                                                           ifelse(grepl(pattern = "ETH2",x=clumped$Sample_Name, ignore.case = TRUE), "ETH-2",
                                                                                                                                                  ifelse(grepl(pattern = "ETH3", x=clumped$Sample_Name, ignore.case = TRUE),"ETH-3",
                                                                                                                                                         ifelse(grepl(pattern = "ETH4", x=clumped$Sample_Name, ignore.case = TRUE),"ETH-4",
                                                                                                                                                                ifelse(grepl(pattern="ETH 4", x=clumped$Sample_Name, ignore.case = TRUE),"ETH-4",
                                                                                                                                                                       ifelse(grepl(pattern = "v3", x=clumped$Sample_Name, ignore.case = TRUE), "TV03",
                                                                                                                                                                              ifelse(grepl(pattern="chark", x=clumped$Sample_Name, ignore.case = TRUE), "Carmel Chalk",
                                                                                                                                                                                     ifelse(grepl(pattern="enst", x=clumped$Sample_Name, ignore.case = TRUE),"Veinstrom",NA)
                                                                                                                                        )))))))))))))))))))))))

detach(clumped)

unique(clumped$New_Name)
#pulls the unique character strings present in the new name column

# [1] "Carmel Chalk"   "Veinstrom"      "Carrara Marble" "CM Tile"       
# [5] "ETH-1"          "ETH-2"          NA               "ETH-3"         
# [9] "ETH-4"          "TV03"           "IAEA-C1"        "IAEA-C2"       
# [13] "MERCK" 

#Are there any standard names that might need to be fixed manually? If so, which?

#standard names that would need to be fixed manually include those that have NA values present in the Sample Name column suggesting that this data may not have been entered and is missing 

ggplot(data = clumped, aes(x=D47_CDES_Final))+
  geom_histogram()
#creates a histogram of the count of D47 CDES final column

ggplot(data=clumped%>%
         filter(New_Name== "ETH-1"),
       aes(x=D47_CDES_Final))+
  geom_histogram()
#creates a histogram of count of d47 cdes final for samples with the name "ETH-1"

ggplot(data=clumped%>%
         filter(New_Name=="Veinstrom"),
       aes(x=d13C_VPDB_Final))+
  geom_histogram()
#creates a histogram of the count of d13c for Veinstrom samples

ggplot(data=clumped, aes(x=New_Name, y=D47_CDES_Final))+
  geom_boxplot()+
  theme(axis.text.x = element_text(angle=90, vjust=0.5, hjust=1))
#creates a box plot for the standards and the reported d47 values, with standard names on the x axis

#Which of the standards have outliers or naming issues that should be checked manually?

#the standards that fall under the NA category should be checked since all samples should have been ran with a standard. Carmel Chalk, Carrara Marble, and ETH-4 have pretty extreme outliers that should be checked manually. CM Tile, ETH-1, ETH-2, ETH-3, MERCK, and Veinstrom also have outliers however they are not as extreme and may not need to be checked manually. 

ggplot(data=clumped%>%
         filter(New_Name=="Carrara Marble"),
       aes(x=New_Name, y=D47_CDES_Final, fill=Mass_Spec))+
  geom_boxplot()
#creates a boxplot for the d47 values of the Carrara Marble standard broken up by the different mass spec machines. 

#Which three mass spectrometers shows the most concerning potential outliers?

#The BB8 mass spec machine is showing the most concerning potential outliers

clumped%>%
  filter(D47_CDES_Final<0 |D47_CDES_Final>1 &New_Name== "Carrara Marble")

# Replicate                  ID    Analysis    Sample_Name Sample_Weight Mass_Spec
# 1       R54 2016-06-16 16:49:00 CO2 clumped        Cararra          4.21       BB8
# 2       R64 2016-06-22 16:18:00 CO2 clumped Cararra Marble          2.80       BB8
# 3      R304 2017-05-21 23:56:00 CO2 clumped Carrara Marble          0.49       BB8
# 4      R303 2017-05-21 22:26:00 CO2 clumped Carrara Marble          0.50       BB8
# Easotope_Name Sample_Type d13C_VPDB_Final d18O_VPDB_Final d18O_VSMOW_Final
# 1 Carrara Marble     Calcite            2.15           -0.87            30.02
# 2 Carrara Marble     Calcite            2.21           -1.14            29.75
# 3 Carrara Marble     Calcite            2.04           -1.54            29.33
# 4 Carrara Marble     Calcite            2.05           -1.49            29.38
# D47_CDES_Final       New_Name
# 1          2.768 Carrara Marble
# 2         -0.427 Carrara Marble
# 3          4.177 Carrara Marble
# 4          4.627 Carrara Marble

#In your own words, what tasks are being performed by the code above?

#the code above takes the clumped data set and filters any rows that have a d47 value less than 0 OR greater than 1, which also has a New_Name of Carrara Marble

clumped<- clumped%>%
  filter(Replicate != "R54" & Replicate != "R64" & Replicate != "R304" & Replicate != "R303")
#takes clumped data and filters out the replicates that are not (!=) r54, r64,r304,r303

ggplot(data = clumped%>%
         filter(New_Name=="Carrara Marble"),
       aes(x=New_Name, y=D47_CDES_Final, fill=Mass_Spec))+
  geom_boxplot()+
  theme(axis.text.x = element_text(angle=90, vjust=0.5, hjust=1))
#creates a boxplot of the d47 values for the carrara marble standard between the three mass spec machines. after removing the outliers from BB8 the boxplots look much better

ggplot(clumped%>%
         filter(New_Name=="ETH-4"),
       aes(x=New_Name, y=D47_CDES_Final, fill=Mass_Spec))+
  geom_boxplot()+
  theme(axis.text.x= element_text(angle=90, vjust=0.5, hjust=1))
#creates a boxplot of the d47 values for the ETH-4 standard broken out by mass spec machine. Chewbacca mass spec machine has the most outliers and are more extreme.

#How many potential outliers are there for each of the three mass specs?

#BB8 mass spec has 1 potential outlier, chewbacca has 3 potential outliers, and r2dr-sar-bel has 1 potential outlier

clumped%>%
  filter(D47_CDES_Final > 0.75 & New_Name=="ETH-4")
#output is the d47 values greater than 0.75 that have ETH-4 standard name

# Replicate                  ID     Analysis Sample_Name Sample_Weight Mass_Spec
# 1      R661 2016-03-11 03:22:00 CO2 clumpD48    49 ETH-4            NA Chewbacca
# 2      R666 2016-03-14 04:16:00 CO2 clumpD48     3 ETH-4            NA Chewbacca
# 3      R686 2016-04-12 18:25:00 CO2 clumpD48    24 ETH-4            NA Chewbacca
# 4        R7 2016-05-13 02:23:00  CO2 clumped       ETH-4          0.54       BB8
# Easotope_Name Sample_Type d13C_VPDB_Final d18O_VPDB_Final d18O_VSMOW_Final
# 1       ETH-4-1     Calcite           -9.92          -18.18            12.18
# 2       ETH-4-1     Calcite           -9.72          -18.33            12.03
# 3       ETH-4-1     Calcite          -10.07          -18.29            12.07
# 4       ETH-4-1     Calcite          -10.23          -18.95            11.39
# D47_CDES_Final New_Name
# 1          0.808    ETH-4
# 2          0.995    ETH-4
# 3          1.972    ETH-4
# 4          0.888    ETH-4

#Which replicates does your code indicate that should we consider removing?

#From the code we should consider removing replicates r661, r666, r686, and r7