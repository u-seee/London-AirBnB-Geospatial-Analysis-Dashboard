num_listings <- function(range){
  filter(listings_2, price >= range[1], price <= range[2]) %>% 
    nrow()
}


make_plots <- function(range, choice){
  filtered_listings <- filter(listings_2, price >= range[1], price <= range[2])
  # Set the correct if-else conditions
  if (choice == "Box plots"){
    filtered_listings %>%
      ggplot(aes(y = price, x = room_type)) + geom_boxplot() + theme_classic()
  } else if (choice == "Violin plots"){
    filtered_listings %>%
      ggplot(aes(y = price, x = room_type)) + geom_violin() + theme_classic()
  }
}


num_private_rooms <- function(range){
  filter(listings_2, price >= range[1], price <= range[2]) %>%
    summarise(prop = sum(room_type == "Private room") / n() * 100) %>%
    pull(prop) %>% round(2)
}


median_price <- function(range){
  filter(listings_2, price >= range[1], price <= range[2]) %>%
    pull(price) %>% 
    median() %>% 
    round(2)
}




