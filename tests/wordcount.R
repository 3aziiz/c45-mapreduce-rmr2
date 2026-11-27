library(rmr2)
rmr.options(backend = "local")

textes <- to.dfs(c("hello world", "hello R", "world of mapreduce"))

res <- mapreduce(
  input = textes,
  map = function(k, v) {
    mots <- unlist(strsplit(v, " "))
    keyval(mots, 1)
  },
  reduce = function(k, vv) keyval(k, sum(vv))
)

print(from.dfs(res))