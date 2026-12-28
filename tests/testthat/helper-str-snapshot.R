# R-devel (4.7) adds a space before list-valued attribute descriptions.
normalize_str_snapshot = function(x) {
  sub('^([[:space:].]*- attr\\(\\*, "[^"]+"\\)=) List of ([0-9]+)$',
      "\\1List of \\2", x)
}
