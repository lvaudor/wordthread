wot_riches <- data.frame(
id = paste0("txt",1:10),
text = c(
  "In the box are a diamond and pearls.",
  "I have diamonds and gold and all kinds of riches.",
  "Her grandma's pearls around her neck.",
  "I need gold! Not money.",
  "Money money money must be funny in a rich man's world.",
  "There are gold flakes in the water.",
  "Remember diamonds are a girl's best friend",
  "In the pirate's chest: diamonds, pearls, gold, emeralds and rubies.",
  "There's nothing in my pockets.",
  "What a gold mine, this."
)
)
usethis::use_data(wot_riches, overwrite=TRUE)
