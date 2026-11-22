test_that("Lorentz boosts preserve the metric and rapidity velocity relation", {
  for(direction in list(c(1,0),c(1,2,3))) {
    B <- lorentz_boost_3d(.7,direction); p <- length(direction)
    J <- diag(c(rep(1,p),-1))
    expect_equal(t(B)%*%J%*%B,J,tolerance=1e-12)
    expect_equal(lorentz_boost_3d(-.7,direction)%*%B,diag(p+1),tolerance=1e-12)
    expect_equal(sqrt(sum(B[seq_len(p),p+1]^2))/B[p+1,p+1],tanh(.7),tolerance=1e-12)
  }
})

test_that("light cones and hyperboloids recover the signed interval", {
  for(interval in c(-1,0,1)) {
    p <- ggplot2::ggplot()+stat_light_cone_3d(apex=c(.4,-.2,.3),interval=interval,speed=2,n=c(12,8)) + coord_3d()
    d <- ggplot2::layer_data(p)
    expect_equal(4*(d$z-.3)^2-(d$x-.4)^2-(d$y+.2)^2,rep(interval,nrow(d)),tolerance=1e-11)
    expect_silent(validate_scene_packet(stats_scene(p)$packet))
  }
  p <- ggplot2::ggplot(data.frame(x=c(0,2),y=c(0,1),t=c(0,3)),ggplot2::aes(x,y,t=t))+
    stat_light_cone_3d(n=8)+coord_3d()
  expect_equal(sort(unique(ggplot2::layer_data(p)$event)),1:2)
  p <- ggplot2::ggplot()+stat_light_cone_3d(interval=1,sheet="future",boost=lorentz_boost_3d(.5,c(1,0)),n=10)+coord_3d()
  d <- ggplot2::layer_data(p)
  expect_equal(d$z^2-d$x^2-d$y^2,rep(1,nrow(d)),tolerance=1e-11)
  expect_equal(d$klein_x,d$x/d$z,tolerance=1e-12)
  expect_equal(d$klein_y,d$y/d$z,tolerance=1e-12)
  expect_true(all(d$klein_x^2+d$klein_y^2<1))
})

test_that("Flamm embedding has the Schwarzschild spatial metric", {
  p <- ggplot2::ggplot()+stat_embedding_3d(rs=2,n=c(16,12))+coord_3d()
  d <- ggplot2::layer_data(p); r <- sqrt(d$x^2+d$y^2)
  expect_equal(d$z^2,8*(r-2),tolerance=1e-10)
  sample <- matrix(c(.4,.8),1)
  derivatives <- parametric_derivatives_3d(function(uv) flamm_surface_3d(uv[,1],uv[,2],2),sample,c(1e-5,1e-5),FALSE)
  expect_equal(sum(derivatives$ru^2),(2+.8^2)^2,tolerance=1e-8)
  expect_equal(sum(derivatives$rv^2),4*.8^2+8,tolerance=1e-8)
  expect_equal(sum(derivatives$ru*derivatives$rv),0,tolerance=1e-8)
  expect_error(stat_embedding_3d(rs=2,r=c(1,4)),"outside")
})

test_that("gravity lattice draws radial lengths at their proper Schwarzschild length", {
  rs <- .3
  expect_equal(schwarzschild_proper_3d(1.4,rs)-schwarzschild_proper_3d(.5,rs),
    integrate(function(r) 1/sqrt(1-rs/r),.5,1.4,rel.tol=1e-12)$value,tolerance=1e-9)
  origin <- function(rs) data.frame(x=0,y=0,z=0,rs=rs)
  flat <- gravity_lattice_3d(origin(0),1,4,6,"lines")
  expect_equal(flat$r,sqrt(flat$x^2+flat$y^2+flat$z^2),tolerance=1e-12)
  expect_equal(flat$lapse,rep(1,nrow(flat)))
  nodes <- gravity_lattice_3d(origin(rs),1,4,6,"nodes")
  drawn <- sqrt(nodes$x^2+nodes$y^2+nodes$z^2)
  expect_true(all(nodes$r>rs&drawn>0&drawn<=nodes$r+1e-12))
  corner <- nodes$r==max(nodes$r)
  expect_equal(drawn[corner],nodes$r[corner],tolerance=1e-12)
  expect_equal(max(nodes$r)-drawn,schwarzschild_proper_3d(max(nodes$r),rs)-schwarzschild_proper_3d(nodes$r,rs),tolerance=1e-12)
  expect_equal(nodes$lapse,sqrt(1-rs/nodes$r),tolerance=1e-12)
  p <- ggplot2::ggplot(data.frame(rs=c(0,rs),k=1:2),ggplot2::aes(rs=rs))+
    stat_gravity_lattice_3d(breaks=3,n=4)+ggplot2::facet_wrap(~k)+coord_3d()
  d <- ggplot2::layer_data(p)
  expect_equal(range(d$lapse[d$PANEL==1]),c(1,1))
  expect_lt(min(d$lapse[d$PANEL==2]),1)
  expect_silent(validate_scene_packet(stats_scene(ggplot2::ggplot()+stat_gravity_lattice_3d(breaks=3,n=4)+coord_3d())$packet))
  expect_error(stat_gravity_lattice_3d(rs=-1),"nonnegative")
})

test_that("several masses add their displacements and potentials", {
  earth <- data.frame(x=0,y=0,z=0,rs=.2)
  one <- gravity_lattice_3d(earth,1,4,6,"nodes")
  massless <- gravity_lattice_3d(rbind(earth,data.frame(x=.6,y=0,z=0,rs=0)),1,4,6,"nodes")
  expect_equal(massless[c("x","y","z","lapse")],one[c("x","y","z","lapse")],ignore_attr=TRUE)
  two <- gravity_lattice_3d(rbind(earth,data.frame(x=.6,y=0,z=0,rs=.05)),1,4,6,"nodes")
  expect_equal(nrow(two),nrow(one))
  expect_true(all(two$lapse<=one$lapse+1e-12))
  expect_true(any(two$lapse<one$lapse-1e-6))
  expect_gt(max(abs(two$x-one$x)),0)
  p <- ggplot2::ggplot(data.frame(x=c(0,.6),y=0,z=0,rs=c(.2,.05)),ggplot2::aes(x,y,z=z,rs=rs))+
    stat_gravity_lattice_3d(breaks=4,n=6,what="nodes")+coord_3d()
  expect_equal(sort(ggplot2::layer_data(p)$lapse),sort(two$lapse),tolerance=1e-12)
})
