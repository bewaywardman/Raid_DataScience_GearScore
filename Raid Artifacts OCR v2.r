## readying of phone recordings

# ffmpeg -i testshort.mp4 -filter:v "crop=370:355:80:400" testshortcut.mp4

# v2 ffmpeg -i RaidArtifsLongVideo.mp4 -filter:v "crop=270:220:80:367" RaidArtifsLongVideoCut.mp4

## Script


# Video OCR Script
# This script extracts frames from a video file and applies OCR to each frame
setwd("~/RaidReader")

# Load required libraries
library(av)          # For video processing
library(tesseract)   # For OCR
library(magick)      # For image processing
library(dplyr)       # For data manipulation
#"HPAKTDFSPCREMGUNL%0123456789auntletshpovm"


#raidengine <- tesseract(options = list(tessedit_char_whitelist = "0123456789%"))


# Function to perform OCR on video frames
video_ocr <- function(video_path, output_dir = "temp_frames", fps = NULL) {
  
  # Check if video file exists
  if (!file.exists(video_path)) {
    stop("Video file not found: ", video_path)
  }
  
  # Create temporary directory for frames
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  # Get video info
  video_info <- av_media_info(video_path)
  cat("Video duration:", video_info$duration, "seconds\n")
  cat("Video dimensions:", video_info$video$width, "x", video_info$video$height, "\n")
  
  # Set fps if not provided (default to 1 frame per second to avoid too many frames)
  if (is.null(fps)) {
    fps <- 20
  }
  
  cat("Extracting frames at", fps, "fps...\n")
  
  # Extract frames from video
  frame_pattern <- file.path(output_dir, "frame_%04d.png")
  av_video_images(video_path, destdir = output_dir, format = "png", fps = fps)
  
  # Get list of extracted frame files
  frame_files <- list.files(output_dir, pattern = "image_\\d+\\.png", full.names = TRUE)
  frame_files <- sort(frame_files)  # Ensure proper order
  
  if (length(frame_files) == 0) {
    stop("No frames were extracted from the video")
  }
  
  cat("Found", length(frame_files), "frames\n")
  
  # Initialize OCR engine
  ocr_engine <- tesseract(language = "eng")
  
  # Initialize results dataframe
  results <- data.frame(
    frame_number = integer(),
    text = character(),
    stringsAsFactors = FALSE
  )
  
  # Process each frame
  cat("Processing frames with OCR...\n")
  pb <- txtProgressBar(min = 0, max = length(frame_files), style = 3)
  
  #frame_files_nums = gsub("temp_frames/image_","",frame_files)
  #frame_files_nums = as.numeric(gsub("[.]png","",frame_files_nums))
  
  #frame_files = frame_files[which(frame_files_nums >=33)]
  
  for (i in seq_along(frame_files)) {
    print(i)
    tryCatch({
      # Read image
      img <- image_read(frame_files[i])
      
       #Optional: Enhance image for better OCR results
       #You can uncomment and modify these lines based on your needs
       img <- image_enhance(img)
       img <- image_contrast(img, sharpen = 1)
       img <- image_resize(img, "500%")  # Upscale for better OCR
      
      # Perform OCR
      ocr_text <- ocr(img, engine = ocr_engine)
      
      # Clean up the text (remove extra whitespace and newlines)
      ocr_text <- gsub("\\s+", " ", ocr_text)
      ocr_text <- trimws(ocr_text)
      
      # Add to results
      results <- rbind(results, data.frame(
        frame_number = i,
        text = ocr_text,
        stringsAsFactors = FALSE
      ))
      
    }, error = function(e) {
      # If OCR fails for this frame, add empty text
      results <<- rbind(results, data.frame(
        frame_number = i,
        text = "",
        stringsAsFactors = FALSE
      ))
      cat("\nError processing frame", i, ":", e$message, "\n")
    })
    
    setTxtProgressBar(pb, i)
  }
  
  close(pb)
  
  # Clean up temporary files
  cat("\nCleaning up temporary files...\n")
  unlink(output_dir, recursive = TRUE)
  
  cat("OCR processing complete!\n")
  cat("Total frames processed:", nrow(results), "\n")
  cat("Frames with text found:", sum(nchar(results$text) > 0), "\n")
  
  return(results)
}

# Example usage
# Replace "path/to/your/video.mp4" with your actual video file path
video_file <- "RaidArtifsLongVideoCut.mp4"

# Process video (adjust fps as needed - lower fps = fewer frames to process)
result_df <- video_ocr(video_file, fps = 20)

# Display first few rows
head(result_df)

# Save results to CSV
write.csv(result_df, "results_raidartifs.CSV", row.names = FALSE)

# Optional: Filter frames that contain text
frames_with_text <- result_df[nchar(result_df$text) > 0, ]
print(paste("Found text in", nrow(frames_with_text), "frames"))

# Optional: Search for specific text patterns
# search_pattern <- "your_search_term"
# matching_frames <- result_df[grepl(search_pattern, result_df$text, ignore.case = TRUE), ]
# print(matching_frames)


# given results

#only want frames beginning with "Set: "
# then 1 word, unless "stone skin"
#then 1 of the types: Shield, Helmet, etc
# sometimes after this +4 +8 +12) etc, rarely seems upscaling can break read, at least one merciless shield 
# reading as shi yen symbol etc
# then a stat, then other stats
# define tuple of stats existing?


# Output would be

# Set Slot Primary 
slots = c("Weapon","Helmet","Shield","Gauntlets","Chestplate","Boots")
setsexisting = c("Life","Offense",
"Defense","Speed","Critical Rate","Crit Damage","Accuracy","Resistance","Lifesteal",
"Fury","Daze","Cursed","Frost","Frenzy","Regeneration","Immunity",
"Relentless","Savage","Destroy","Stun","Toxic",
"Provoke","Retaliation",
"Avenging","Stalwart","Reflex","Curing",
"Cruel","Immortal","Divine Offense",
"Divine Critical Rate","Divine Life","Divine Speed",
"Swift Parry","Resilience","Perception",
"Fatal","Guardian","Protection","Stone Skin","Killstroke",
"Instinct","Bolster","Defiant","Impulse","Zeal","Righteous",
"Supersonic","Merciless","Slayer","Feral","Pinpoint")

statsexisting = c("HP","HP%","ATK","ATK%","DEF","DEF%","SPD","C.RATE%","C.DMG%","RES","ACC")


# In game these have the same label for both % and non %
# either multiple matches or need to gsub HP+ \\s+

#solved gsub("(HP)(\\S+)(\\s+)(\\d+%*)+(.*$)","\\2","HP(6) 7%")

# could do gsubs on outputs of
#paste0 \\1 \\2 \\3 \\4
# with \\1% pasting if \\4 is a % to create a gsub

# gsub("(.*)(HP)(\\s+)(\\d+%*)(.*$)","\\4","ATK 12 HP 300 DEF 6% HP 8%")
# returns the last first, so can remove 

# just search twice
statsexisting = c("HP","ATK","DEF","SPD","C.RATE","C.DMG","RES","ACC")

equipment_data = data.frame("set"="","slot"="","upgraded"=0,"primary_type"="","primary_value"="",
"HP"=0,"HP_PC"=0,"ATK"=0,"ATK_PC"=0,"DEF"=0,"DEF_PC"=0,"SPD"=0,"C.RATE_PC"=0,"C.DMG_PC"=0,"RES"=0,
"ACC"=0,orderid=0,"rawstring"="","rawstringclean"="","frame"=0)

for(n in 33:nrow(results_withscaling)){
  print(n)
  
  token = results_withscaling$text[n] #results_withscaling$text_scale5[n]
  
  equipment_data_temp = data.frame("set"="","slot"="","upgraded"=0,"primary_type"="","primary_value"="","ascend_type"="","ascend_value"="",
                                   "HP"=0,"HP_PC"=0,"ATK"=0,"ATK_PC"=0,"DEF"=0,"DEF_PC"=0,"SPD"=0,"C.RATE_PC"=0,"C.DMG_PC"=0,"RES"=0,"ACC"=0,orderid=n,"rawstring"="","rawstringclean"="","frame"=0)
  
  equipment_data_temp$rawstring=token
  equipment_data_temp$frame = results_withscaling$frame_number[n]
  
  # 6) 2) 8)
  #token = gsub("i2","12",token)
  #token = gsub("i6","16",token)
  #token = gsub("W6","16",token)
  #token = gsub("M6","16",token)
  
  token = gsub("“","",token)
  
  #token = gsub("[[]","",token) handled in glyph bonuses below
  #token = gsub("[]]","",token)
  #token = gsub("MAX","",token)
  token = gsub(",","",token,fixed=TRUE)
  token = gsub("C. DMG","C.DMG",token)
  token = gsub("C. RATE","C.RATE",token)
  token = gsub("\\s+"," ",token)
  token = gsub(" it "," 11 ",token)
  token = gsub(" A4+1"," 4+1",token,fixed=TRUE)
  token = gsub(" A+1"," 4+1",token,fixed=TRUE)
  token = gsub(" A+"," 4+",token,fixed=TRUE)
  token = gsub(" y"," 7",token,fixed=TRUE)
  token = gsub(" a)"," 15",token,fixed=TRUE)
  token = gsub(" ?"," 17",token,fixed=TRUE)
  token = gsub(" is)"," 15",token,fixed=TRUE)
  token = gsub(" Ws"," 17",token,fixed=TRUE)
  token = gsub(" Dis"," 17",token,fixed=TRUE)
  token = gsub(" is"," 17",token,fixed=TRUE)
  token = gsub(" vs"," 17",token,fixed=TRUE)
  token = gsub(" i2"," 12",token,fixed=TRUE)
  token = gsub(" a2"," 12",token,fixed=TRUE)
  token = gsub(" fe)"," 9",token,fixed=TRUE)
  token = gsub(" fe)"," 9",token,fixed=TRUE)
  token = gsub(" NI "," ATK ",token,fixed=TRUE)
  token = gsub(" XOO "," ACC ",token,fixed=TRUE)
  token = gsub(" AGG "," ACC ",token,fixed=TRUE)
  token = gsub(" SPP "," SPD ",token,fixed=TRUE)
  #token = gsub(" if(\\s|$)"," ACC ",token)
  #token = gsub(" [)](\\s|$)"," 9 ",token)
  #token = gsub(" 2D(\\s|$)"," 25 ",token)
   
  
  if(grepl("\\sSPD\\d+\\s",token,ignore.case = TRUE)){
    token = gsub("SPD","SPD ",token,ignore.case = TRUE)
  }
  
  token = gsub("\\s+"," ",token)
  
  token = toupper(token)
  token = gsub("SET","Set",token)
  
  for(slotfix in slots){
    token = gsub(toupper(slotfix),slotfix,token)
  }
  
  token = gsub(" TK "," ATK ",token)
   
  equipment_data_temp$rawstringclean = token
  
  if(grepl("Set:",token)){
    
    equipment_data_temp$set = gsub("(Set: )(\\w+)( .*$)","\\2",token)
    
    if(equipment_data_temp$set[1] == "STONE"){ equipment_data_temp$set[1] = "STONE SKIN" }
    if(equipment_data_temp$set[1] == "CRIT"){ equipment_data_temp$set[1] = "CRIT DAMAGE" }
    if(equipment_data_temp$set[1] == "CRITICAL"){ equipment_data_temp$set[1] = "CRITICAL RATE" }

    if(equipment_data_temp$set[1] == "DIVINE" & grepl("DIVINE O",token)){ equipment_data_temp$set[1] = "DIVINE OFFENSE" }
    if(equipment_data_temp$set[1] == "DIVINE" & grepl("DIVINE C",token)){ equipment_data_temp$set[1] = "DIVINE CRITICAL RATE" }
    if(equipment_data_temp$set[1] == "DIVINE" & grepl("DIVINE L",token)){ equipment_data_temp$set[1] = "DIVINE LIFE" }
    if(equipment_data_temp$set[1] == "DIVINE" & grepl("DIVINE S",token)){ equipment_data_temp$set[1] = "DIVINE SPEED" }
    if(equipment_data_temp$set[1] == "SWIFT"){ equipment_data_temp$set[1] = "SWIFT PARRY" }
    
    token = gsub(paste0("^.*",equipment_data_temp$set[1],"\\s+"),"",token)
    
    #NEED TO REMOVE GLYPH BONUSES
    token = gsub("[MAX]","",token,fixed=TRUE)
    token = gsub("[(]\\d+[)]","",token)
	
  	#sideeffect eg #+12) -> 2) which is actually fine since I just map 2) -> 12 etc, but could cause unintended issues..
  	#token = gsub("[+]\\d+(?![)])","",token,perl = TRUE)
  
  	token = gsub("[+]\\d{3}(?![)]|\\d)","",token,perl = TRUE)
  	token = gsub("[+]\\d{2}(?![)]|\\d)","",token,perl = TRUE)
  	token = gsub("[+]\\d{1}(?![)]|\\d)","",token,perl = TRUE) 
	
    statlist = rep("",6)
    statlistvals = rep("",6)
    
    for(iter in 6:1){
      token = paste0(" ",token," ")
      token = gsub("\\s+"," ",token)
      tokenextract = gsub("(^.*)(\\s\\S+\\s\\d+%*)(.*$)","\\2",token)

        if(!tokenextract == token & trimws(gsub("(\\S+)(\\s.*$)","\\1",tokenextract)) %in% toupper(statsexisting)){
          token = gsub(tokenextract," ",token,fixed=TRUE)
          tokenextract = trimws(tokenextract)
          statlistvals[iter] = gsub("(.+)(\\s)(.+)","\\3",tokenextract)
          statlist[iter] = gsub("(.+)(\\s)(.+)","\\1",tokenextract)
        } else { break }
    }

  
    for(slotseek in slots){
      if(grepl(slotseek,token)){ 
        equipment_data_temp$slot = slotseek
        token = gsub(paste0("^.*",slotseek)," ",token)
        token = gsub("\\s+"," ",token)
        token = trimws(token)
        break
      }
    }
    
    for(statslist in 6:1){
      if(!statlist[statslist] == ""){
          for(statsearch in statsexisting){
            if(grepl(statsearch,statlist[statslist])){

              if(grepl("%",statlistvals[statslist],fixed=TRUE)){ coln = which(colnames(equipment_data_temp) == paste0(statlist[statslist],"_PC")) }
              if(!grepl("%",statlistvals[statslist],fixed=TRUE)){ coln = which(colnames(equipment_data_temp) == statlist[statslist]) }
              
              if(!any(statlist == "") & statslist == 2 & statlist[1] %in% statsexisting){
                equipment_data_temp$ascend_type = statlist[statslist]
                equipment_data_temp$ascend_value = statlistvals[statslist]
              } else {
                testcond = ifelse(statslist==1,7,statslist)
                if(statslist == 1 | (statlist[testcond-1] == "") | !statlist[testcond-1] %in% statsexisting){
                  equipment_data_temp$primary_type = statlist[statslist]
                  equipment_data_temp$primary_value = statlistvals[statslist]
                } else { equipment_data_temp[,coln] = statlistvals[statslist]  }
                break
              }
            }
          }
      }
    }

    for(upgr in c(6,2,8,4)){
      if(grepl(paste0(upgr,")*"),token)){
        if(upgr == 6){ equipment_data_temp$upgraded = 16 }
        if(upgr == 2){ equipment_data_temp$upgraded = 12 }
        if(upgr == 8){ equipment_data_temp$upgraded = 8 }
        if(upgr == 4){ equipment_data_temp$upgraded = 4 }
        break
      }
    }
    
    equipment_data = merge(equipment_data,equipment_data_temp,all=TRUE)
  }
}


equipment_data_numbers = equipment_data[,c(17:19,1,2,3,4,5,20,21,22,6:16)]


for(n in c(11:22)){
  equipment_data_numbers[,n] = as.numeric(gsub("%+","",equipment_data_numbers[,n]))
  equipment_data_numbers[is.na(equipment_data_numbers[,n]),n] = 0 
}

equipment_data_numbers$primaryclass = "flat"
equipment_data_numbers$primaryclass[which(grepl("%",equipment_data_numbers$primary_value))] = "percent"
equipment_data_numbers$primary_value[which(grepl("%",equipment_data_numbers$primary_value))] = gsub("%","",equipment_data_numbers$primary_value[which(grepl("%",equipment_data_numbers$primary_value))])


equipment_data_numbers = equipment_data_numbers[order(equipment_data_numbers[,1]),]

library(stringr)
equipment_data_numbers$set = str_to_title(equipment_data_numbers$set)

equipment_data_numbers_backup = equipment_data_numbers


equipment_data_numbers$rmv = 0

for(n in 2:nrow(equipment_data_numbers)){
  if(all(equipment_data_numbers[n,-c(1,2,3,6,9,24)] == equipment_data_numbers[(n-1),-c(1,2,3,6,9,24)])){
    equipment_data_numbers$rmv[n] = 1
  } 
}

equipment_data_numbers = equipment_data_numbers[equipment_data_numbers$rmv == 0,]
equipment_data_numbers = equipment_data_numbers[,c(1:(ncol(equipment_data_numbers)-1))]
# First table set multiplier,2nd number value primary and ascends, 11 substat numbers
# Ignore ascends for simplicity, these can be forced ingame to whatever

equipment_data_numbers_fixes = equipment_data_numbers

for(n in slots){
  manualfixrows = which(grepl(n,equipment_data_numbers_fixes$rawstringclean,ignore.case=TRUE) & equipment_data_numbers_fixes$slot == "")
  
  print(n)
  print(length(manualfixrows))
  if(length(manualfixrows) > 0){
    equipment_data_numbers_fixes$slot[manualfixrows] = n
  }
}

manualfixrows = which(grepl("Shie",equipment_data_numbers_fixes$rawstringclean,ignore.case=TRUE) & equipment_data_numbers_fixes$slot == "")
equipment_data_numbers_fixes$slot[manualfixrows] = "Shield"

equipment_data_numbers_fixes = equipment_data_numbers_fixes[order(equipment_data_numbers_fixes$orderid),]
equipment_data_numbers_fixes = equipment_data_numbers_fixes[-1,]

#Set corrections
for(setsearch in setsexisting){
  if(any(equipment_data_numbers_fixes$set == setsearch)){
    setbegin = which(equipment_data_numbers_fixes$set == setsearch)[1]
    setend = which(equipment_data_numbers_fixes$set == setsearch)[length(which(equipment_data_numbers_fixes$set == setsearch))]
    equipment_data_numbers_fixes$set[setbegin:setend] = setsearch
  } else {print(setsearch)}
}


for(n in toupper(setsexisting)){
  for(slotsn in slots){
    beginr = which(equipment_data_numbers_fixes$slot == slotsn & equipment_data_numbers_fixes$set == n)[1]
    endr = which(equipment_data_numbers_fixes$slot == slotsn & equipment_data_numbers_fixes$set == n)[length(which(equipment_data_numbers_fixes$slot == slotsn & equipment_data_numbers_fixes$set == n))]
    
    if(!is.na(beginr)){
      equipment_data_numbers_fixes$slot[beginr:endr] = slotsn
      equipment_data_numbers_fixes$set[beginr:endr] = setsexisting[which(toupper(setsexisting) == n)]
    }
  }
}

# res 70 acc 70 speed 35 
# flat def atk 150
# flat hp 2000 (2500 but want to exclude helmets)
# %s 36%
# crits 36%

colcorrects = colnames(equipment_data_numbers_fixes)[12:22]
colcorrectsvals = c(2000,36,150,36,150,36,35,36,36,70,70)

equipment_data_numbers_fixes_zs = equipment_data_numbers_fixes


for(colcorrect in 1:length(colcorrects)){
  coln = which(colnames(equipment_data_numbers_fixes) == colcorrects[colcorrect])
  
  #equipment_data_numbers_fixes[,coln] = gsub("%","",equipment_data_numbers_fixes[,coln])

  if(any(equipment_data_numbers_fixes[,coln] > colcorrectsvals[colcorrect])){
    equipment_data_numbers_fixes[which(equipment_data_numbers_fixes[,coln] > colcorrectsvals[colcorrect]),coln] = 0
  }
  
  equipment_data_numbers_fixes_zs[,coln] = 0
    
  for(slotsn in slots){
    sampledata = unique(equipment_data_numbers_fixes[which(toupper(equipment_data_numbers_fixes$slot) == toupper(slotsn)),coln])
    sampledata_ecdf = ecdf(sampledata)
    equipment_data_numbers_fixes_zs[which(toupper(equipment_data_numbers_fixes$slot) == toupper(slotsn)),coln] = sampledata_ecdf(equipment_data_numbers_fixes[which(toupper(equipment_data_numbers_fixes$slot) == toupper(slotsn)),coln])
    equipment_data_numbers_fixes_zs[which(toupper(equipment_data_numbers_fixes$slot) == toupper(slotsn) & equipment_data_numbers_fixes[,coln] == 0),coln] = 0
  }
}

primarysamps = unique(paste0(equipment_data_numbers_fixes_zs$primary_type,equipment_data_numbers_fixes_zs$primaryclass))
primarysamps= primarysamps[-which(primarysamps %in% c("flat","C.DMGflat"))]

primarysamps_maxs = c(265,4080,265,60,60,60,45,60,96,80,96)

for(n in primarysamps){
  relssample = which(paste0(equipment_data_numbers_fixes_zs$primary_type,equipment_data_numbers_fixes_zs$primaryclass) == n)
  sampledata = unique(as.numeric(equipment_data_numbers_fixes_zs$primary_value[relssample]))

  if(any(sampledata > primarysamps_maxs[which(primarysamps == n)])){ sampledata = sampledata[-which(sampledata > primarysamps_maxs[which(primarysamps == n)])] }
  
  sampledata_ecdf = ecdf(sampledata)

  flatval = 3
  if(n %in% c("ATKflat","DEFflat","HPflat")){ flatval = 0.2 }
  
  
  replacesample = which(paste0(equipment_data_numbers_fixes_zs$primary_type,equipment_data_numbers_fixes_zs$primaryclass) == n & equipment_data_numbers_fixes_zs$primary_value %in% sampledata)
  
  coladd = c()
  if(flatval == 3){
    if(!grepl("flat",n)){ coladd = which(colnames(equipment_data_numbers_fixes_zs) == paste0(equipment_data_numbers_fixes_zs$primary_type[relssample[1]],"_PC")) }
    if(grepl("flat",n)){ coladd = which(colnames(equipment_data_numbers_fixes_zs) == equipment_data_numbers_fixes_zs$primary_type[relssample[1]]) }
  }
  
  if(flatval == 0.2){ 
    coladd = which(colnames(equipment_data_numbers_fixes_zs) == equipment_data_numbers_fixes_zs$primary_type[relssample[1]])
  }
  
  if(length(coladd) > 0){
    equipment_data_numbers_fixes_zs[replacesample,coladd] = equipment_data_numbers_fixes_zs[replacesample,coladd] + flatval*sampledata_ecdf(equipment_data_numbers_fixes_zs$primary_value[replacesample])
  }
}

setsweights = data.frame("set"=setsexisting,"dps_atk_acc"=1,
"dps_atk"=1,"dps_def_acc"=1,"dps_def"=1,"dps_hp_acc"=1,"dps_hp"=1,"dps_atkhp"=1,"dps_maxhp"=1,
"support_atk_acc"=1,"support_atk"=1,"support"=1,"support_acc"=1,"speed"=1,"speed_acc"=1,"support_resacc"=1
,"support_res"=1,"dps_atkres"=1)

statsweights = setsweights
statsweights = statsweights[c(1:11),]

statsweights[c(1:11),1] = c("HP","HP_PC","ATK","ATK_PC","DEF","DEF_PC","SPD","C.RATE_PC","C.DMG_PC","RES","ACC")
colnames(statsweights)[1] = "stat"

#flats bad
statsweights[which(statsweights$stat %in% c("HP","ATK","DEF")),c(2:ncol(statsweights))] = 0.1

statsweights[which(statsweights$stat == "SPD"),c(2:ncol(statsweights))] = 4

statsweights[which(statsweights$stat == "RES"),which(!grepl("RES",colnames(setsweights),ignore.case = TRUE))[-1]] = 0
statsweights[which(statsweights$stat == "RES"),which(grepl("RES",colnames(setsweights),ignore.case = TRUE))] = 10

statsweights[which(statsweights$stat == "ACC"),which(!grepl("ACC",colnames(setsweights),ignore.case = TRUE))[-1]] = 0

statsweights[which(statsweights$stat == "ATK_PC"),which(!grepl("ATK",colnames(setsweights),ignore.case = TRUE))[-1]] = 0.3
statsweights[which(statsweights$stat == "ATK_PC"),which(grepl("ATK",colnames(setsweights),ignore.case = TRUE))] = 5
statsweights[which(statsweights$stat == "DEF_PC"),which(grepl("DEF",colnames(setsweights),ignore.case = TRUE))] = 5
statsweights[which(statsweights$stat == "HP_PC"),which(grepl("HP",colnames(setsweights),ignore.case = TRUE))] = 5

statsweights[which(statsweights$stat == "DEF_PC"),which(grepl("SUPPORT",colnames(setsweights),ignore.case = TRUE))] = 3
statsweights[which(statsweights$stat == "HP_PC"),which(grepl("SUPPORT",colnames(setsweights),ignore.case = TRUE))] = 3


statsweights[which(statsweights$stat == "C.RATE_PC"),which(grepl("DPS",colnames(setsweights),ignore.case = TRUE))] = 6
statsweights[which(statsweights$stat == "C.DMG_PC"),which(grepl("DPS",colnames(setsweights),ignore.case = TRUE))] = 5

statsweights[which(statsweights$stat == "SPD"),which(grepl("SPEED",colnames(setsweights),ignore.case = TRUE))] = 10
statsweights[which(statsweights$stat == "ACC"),which(grepl("ACC",colnames(setsweights),ignore.case = TRUE))] = 8

equipment_data_scores = equipment_data_numbers_fixes_zs[,c(1,4,5,7)]
for(n in 2:ncol(statsweights)){
  equipment_data_scores[,ncol(equipment_data_scores)+1] = 0
  colnames(equipment_data_scores)[ncol(equipment_data_scores)] = colnames(statsweights)[n]
}

equipment_data_scores$ScoreMax = 0
equipment_data_scores$ScoreMin = 0

for(n in 1:nrow(equipment_data_scores)){
  for(m in 2:ncol(statsweights)){
    equipment_data_scores[n,m+3] = sum(equipment_data_numbers_fixes_zs[n,12:22]*statsweights[,m])
  }
  equipment_data_scores$ScoreMax[n] = max(equipment_data_scores[n,c(5:21)])
  equipment_data_scores$ScoreMin[n] = min(equipment_data_scores[n,c(5:21)])
}

equipment_data_scores$rawstring = equipment_data_numbers_fixes_zs$rawstring
write.csv(equipment_data_scores,file="equipment_data_scores.csv",row.names=FALSE)


equipment_data_scores_z = equipment_data_scores

equipment_data_scores_z$rels = 1
equipment_data_scores_z$rels[which(equipment_data_scores_z$slot == "Weapon" & equipment_data_scores_z$primary_type != "ATK")] = 0
equipment_data_scores_z$rels[which(equipment_data_scores_z$slot == "Shield" & equipment_data_scores_z$primary_type != "DEF")] = 0
equipment_data_scores_z$rels[which(equipment_data_scores_z$slot == "Helmet" & equipment_data_scores_z$primary_type != "HP")] = 0

for(coln in 5:21){
  equipment_data_scores_z[,coln] = 0
  
  for(slotn in slots){
    rowsn = which(equipment_data_scores_z$slot == slotn & equipment_data_scores_z$rels == 1)
    
    rown_ecdf = ecdf(equipment_data_scores[rowsn,coln])
    equipment_data_scores_z[rowsn,coln] = rown_ecdf(equipment_data_scores[rowsn,coln])
    
    print(coln)
    print(slotn)
    print(length(rowsn))
  }
}

equipment_data_scores_z$ScoreMax = 0
equipment_data_scores_z$ScoreMin = 0

for(n in 1:nrow(equipment_data_scores_z)){
  equipment_data_scores_z$ScoreMax[n] = max(equipment_data_scores_z[n,c(5:21)])
  equipment_data_scores_z$ScoreMin[n] = min(equipment_data_scores_z[n,c(5:21)])
}

ggplot(equipment_data_scores,aes(ScoreMax,fill=slot))+geom_histogram()+facet_wrap(~slot)
ggplot(equipment_data_scores,aes(x=ScoreMin,y=ScoreMax,colour=slot))+geom_point()+facet_wrap(~slot)

ggplot(equipment_data_scores,aes(ScoreMax,fill=primary_type))+geom_histogram()+facet_wrap(~slot)

ggplot(equipment_data_scores[equipment_data_scores$slot == "Boots",],aes(speed_acc,fill=primary_type))+geom_histogram()


ggplot(equipment_data_scores,aes(x=ScoreMin,y=ScoreMax,colour=primary_type))+geom_point()+facet_wrap(~slot)
ggplot(equipment_data_scores_z,aes(x=ScoreMin,y=ScoreMax,colour=primary_type))+geom_point()+facet_wrap(~slot)
