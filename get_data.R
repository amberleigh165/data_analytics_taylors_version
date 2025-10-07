
#This brings in the pacman package, which will check to see if the packages are
#installed and install and load them for us if they are not already
#install.packages("pacman")
#library(pacman)

p_load(geniusr,dplyr, tidytext)

#ts artist id get_artist(1177)

# search_artist(search_term = "Taylor Swift")

taylor_songs <- get_artist_songs_df(artist_id = 1177, sort = c("popularity"))

#for each song, get the lyric information?
for (i in 1:length(taylor_songs$song_id)){
  print(i)
  print(taylor_songs$song_id[i])
  
}#end for