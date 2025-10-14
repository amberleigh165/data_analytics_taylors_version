# This brings in the pacman package, which will check to see if the packages are
# installed and install and load them for us if they are not already
# install.packages("pacman")
# library(pacman)

# There is a taylor swift package for R that shows promise of being updated for
# TLOASG so I'm using that
# stand on the shoulders of giants
p_load(taylor, dplyr, tidytext, sentimentr, tidyr, styler, tm, koRpus )

#install.koRpus.lang("en")

library(koRpus.lang.en)

#source: https://www.kaggle.com/datasets/amirsher/the-new-dalechall-familiar-words-list?resource=download
dale_chall_list <- read.table("dale-chall-list.txt")


# track_row <- which(track_lyrics$track_name == "Cruel Summer")
# dat <- track_lyrics$lyrics[[track_row]]

# emo <- emotion(dat$lyric)

# sent <- sentiment(dat$lyric)

# dat2 <- pivot_wider(emo, names_from = emotion_type, values_from = c(emotion, emotion_count))


all_songs <- taylor_all_songs

all_songs <- all_songs %>%
  filter(track_name != "Silent Night")
# all_songs$track_name <- gsub(pattern = "[[:punct:]]", replacement= '', all_songs$track_name)

all_lyric_emotions <- NULL

# theres a smarter way of doing this w/o a loop like with a group etc but i am lazy rn
for (i in 1:nrow(all_songs)) {

  cur_song <- all_songs[i, ]

  cur_lyrics <- cur_song %>% unnest(lyrics)

  cur_emotions <- pivot_wider(emotion(cur_lyrics$lyric), names_from = emotion_type, values_from = c(emotion, emotion_count))

  cur_lyrics <- cur_lyrics %>% left_join(y = cur_emotions, by = join_by(line == element_id))

  all_lyric_emotions <- rbind(all_lyric_emotions, cur_lyrics)
} # end of for loop

song_Analysis <- NULL

#run emotion algo for the entire song? would this change anything vs the sum of the output line by line?
for (i in 1:nrow(all_songs)) {
  
  #i <- 318
  cur_song <- all_songs[i, ]
  
  print(cur_song$track_name)
  
 
  cur_lyrics_combined <- paste(cur_song$lyrics[[1]]$lyric , collapse = " ")
  
  lyric_clean <- gsub(x = cur_lyrics_combined, pattern = "\\.{2,}", replacement= "")
  
  lyric_clean <- gsub(x = lyric_clean, pattern = "\\?[\n\\s]*", replacement= "")
  
  lyric_clean <- gsub(x = lyric_clean, pattern = "\\:[\n\\s]*", replacement= "")
  
  lyric_clean <- gsub(x = lyric_clean, pattern = "\\.[\n\\s]*", replacement= "")
  
  lyric_clean <- gsub(x = lyric_clean, pattern = "\\![\n\\s]*", replacement= "")
  
  lyric_clean <- gsub(x = lyric_clean, pattern = "\\!.[\n\\s]*", replacement= "")
  
  cur_emotions <- pivot_wider(emotion(lyric_clean), names_from = emotion_type, values_from = c(emotion, emotion_count))
  
  print(nrow(cur_emotions))
  
  if (nrow(cur_emotions) > 1) break
  #readability
  
  cur_lyrics_combined_sentances <- paste(cur_song$lyrics[[1]]$lyric , collapse = ". ")
  
  writeLines(cur_lyrics_combined_sentances, "curLyrics.txt")
  
  tokLyrics <- tokenize("curLyrics.txt", lang = "en")
  
  readingOutputs <- readability(tokLyrics, word.list = list(Dale.Chall=dale_chall_list), quiet = TRUE)
  
  cur_emotions$DaleChallGrade <- readingOutputs@Dale.Chall$grade
  
  cur_emotions$DaleChallAge <-readingOutputs@Dale.Chall$age
  
  cur_emotions$DaleChallPercent <-readingOutputs@Dale.Chall$pct
  
  cur_emotions$FleschReadingEase <- readingOutputs@Flesch$RE
  
  cur_emotions$FleschGrade <- readingOutputs@Flesch$grade
  
  cur_emotions$songname <- cur_song$track_name
  
  cur_emotions$row <- i
  
  diversity <- lex.div(tokLyrics, char=c(), quiet = TRUE)
  
  cur_emotions <- cbind(cur_emotions, t(data.frame(diversity[1:14])))
  print("here!!!")
  song_Analysis <- rbind(song_Analysis, cur_emotions)
  print("fin")
  
  ###
  
  
  #cur_lyrics <- cur_lyrics %>% left_join(y = cur_emotions, by = join_by(line == element_id))
  
  #all_lyric_emotions <- rbind(all_lyric_emotions, cur_lyrics)
} # end of for loop




