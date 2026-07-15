# Declare data frame columns as global variables to pass R CMD check
if (getRversion() >= "2.15.1") {
  utils::globalVariables(c("status"))
}
