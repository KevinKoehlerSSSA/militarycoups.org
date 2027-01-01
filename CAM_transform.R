cam_wide <- pivot_wider(cam_list,
                        names_from=no,
                        names_sep = "",
                        values_from = c(coup, combat, successful, date)) %>%
  mutate(yn=as.Date(paste(year,"-01-01",sep=""))) %>%
  pad(by="yn",
      interval = "year", 
      group = "cowcode",
      start_val = as.Date("1950-01-01"),
      end_val = as.Date("2020-01-01")) %>%
  mutate(year=year(yn)) %>%
  relocate(year) %>%
  arrange(cowcode, year) %>%
  group_by(cowcode) %>%
  fill(country, .direction="updown") %>%
  fill(region, .direction="updown") %>%
  dplyr::select(-yn)