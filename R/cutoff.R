

new.cutoff.func = function(n.in, n.itt.in, q.limit.in){
  set.seed(1)
  sim.std.ori = matrix(stats::rnorm(n.in*n.itt.in, 0, 1), nrow = n.itt.in, ncol = n.in)
  sim.mean = apply(sim.std.ori, 1, mean)
  sim.sd = apply(sim.std.ori, 1, stats::sd)
  sim.std.norm = (sim.std.ori-matrix(sim.mean, nrow = n.itt.in, ncol = n.in))/
    matrix(sim.sd, nrow = n.itt.in, ncol = n.in)

  k.func = function(k.root){
    return(mean(apply(sim.std.norm>k.root, 1, sum)>0)-(q.limit.in/2))
  }

  k.temp = stats::uniroot(k.func, interval = c(0, 20))$root

  return(k.temp)
}
