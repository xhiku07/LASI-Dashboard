install.packages(c("usethis", "gitcreds"))
usethis::use_git_config(user.name = "xhiku07", user.email = "chikudhok@gmail.com")
dir.create("data")
usethis::create_github_token()
usethis::use_git()               # makes the first commit
gitcreds::gitcreds_set()         # paste the token
usethis::use_github()