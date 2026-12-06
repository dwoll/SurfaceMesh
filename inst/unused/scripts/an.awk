/^\.+ / {
  d=length($1); p=$2; stack[d]=p
  if (p ~ /\/include\/boost\//) {
    src = (p ~ /win-library\/4\.6\/BH\//) ? "BH" : "SYS"
    rel=p; sub(/^.*\/include\/boost\//,"boost/",rel)
    seen[rel]=src
    if (src=="SYS" && !(rel in par)) {
      par[rel]=stack[d-1]; k=d-1
      while (k>1 && stack[k] ~ /\/include\/boost\//) k--
      anc[rel]=stack[k]
    }
  }
}
END { for (r in seen) if (seen[r]=="SYS") print r "\t" par[r] "\t" anc[r]
      for (r in seen) c[seen[r]]++; print "BH=" c["BH"] " SYS=" c["SYS"] > "/dev/stderr" }
