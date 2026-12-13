string.break.line <- function(string) {
  if(! is.character(string)) {
    string <- as.character(string)
  }
  
  ifelse(string == '', '', strsplit(string, '\n', fixed=TRUE))
}
