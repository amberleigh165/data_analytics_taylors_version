
#This brings in the pacman package, which will check to see if the packages are
#installed and install and load them for us if they are not already
#install.packages("pacman")
#library(pacman)

#There is a taylor swift package for R that shows promise of being updated for 
#TLOASG so I'm using that
#stand on the shoulders of giants
p_load(taylor,dplyr, tidytext, sentimentr, tidyr)


#track_row <- which(track_lyrics$track_name == "Cruel Summer")
#dat <- track_lyrics$lyrics[[track_row]]

#emo <- emotion(dat$lyric)

#sent <- sentiment(dat$lyric)

#dat2 <- pivot_wider(emo, names_from = emotion_type, values_from = c(emotion, emotion_count))


all_songs <- taylor_all_songs

all_songs$track_name <- gsub(pattern = "[[:punct:]]", replacement= '', all_songs$track_name)

all_info <- NULL

#theres a smarter way of doing this w/o a loop like with a group etc but i am lazy rn
for (i in 1:nrow(all_songs)){
  #i <- 114
  
  print(i)
  #print()
  
  curSong <- all_songs[i,]
  
  curLyrics <- curSong %>% unnest(lyrics)
  
  curEmotions <- pivot_wider(emotion(curLyrics$lyric), names_from = emotion_type, values_from = c(emotion, emotion_count))
  
  curLyrics <- curLyrics %>% left_join(y = curEmotions, by = join_by(line == element_id))
  
  all_info <- rbind(all_info, curLyrics)
  
  
}


