#' @include space-3d.R frame-globe.R layers-projection-nd.R layers-sweep.R
NULL

check_so4_3d <- function(g) {
  if(!is.matrix(g)||!is.numeric(g)||!identical(dim(g),c(4L,4L))||any(!is.finite(g))||
     max(abs(crossprod(g)-diag(4)))>1e-9||abs(det(g)-1)>1e-9) stop("Spherical isometry must be an SO(4) matrix.",call.=FALSE)
  g
}

# Roots on a great-circle arc of each affine clipping plane n.X + c >= 0.
spherical_clip_segment_3d <- function(X,Y,planes) {
  theta <- sphere_angle_3d(matrix(X,1L),matrix(Y,1L))
  if(pi-theta<1e-10) stop("Antipodal endpoints require an intermediate point.",call.=FALSE)
  inside <- function(Z) all(drop(planes[,1:4,drop=FALSE]%*%Z)+planes[,5L]>=-1e-12)
  if(theta<1e-12) return(if(inside(X)) matrix(c(0,1),1L) else matrix(numeric(),0L,2L))
  V <- (Y-cos(theta)*X)/sin(theta)
  roots <- c(0,theta)
  for(i in seq_len(nrow(planes))) {
    a <- sum(planes[i,1:4]*X); b <- sum(planes[i,1:4]*V); r <- sqrt(a*a+b*b)
    if(r==0||abs(planes[i,5L])>r) next
    phase <- atan2(b,a); angle <- acos(pmin(1,pmax(-1,-planes[i,5L]/r)))
    candidate <- as.vector(outer(c(phase-angle,phase+angle),2*pi*(-1:1),"+"))
    roots <- c(roots,candidate[candidate>0&candidate<theta])
  }
  roots <- sort(unique(roots)); intervals <- cbind(head(roots,-1L),tail(roots,-1L))
  keep <- apply(intervals,1L,function(t) inside(cos(mean(t))*X+sin(mean(t))*V))
  intervals[keep,,drop=FALSE]/theta
}

# The stereographic image of the cap of angular radius r around the pole is
# the outside of the ball of radius cot(r/2). Twice the panel-box circumradius
# keeps every point of the cap, and of its sampled boundary, outside the box.
spherical_pole_radius_3d <- function(extent) 2*atan(1/(2*sqrt(3)*extent))

# A geodesic simplex on S^3 lies in the cap around the normalised sum of its
# corners whose radius reaches the farthest corner. It is culled when that cap
# lies outside one plane n.X + c >= 0: max over the cap of n.X is
# |n| cos(max(0, angle(n, centre) - radius)).
spherical_cull_3d <- function(corners,planes) {
  centre <- Reduce(`+`,corners); size <- sqrt(rowSums(centre^2))
  out <- rep(FALSE,nrow(centre)); ok <- size>0
  if(!any(ok)) return(out)
  centre <- centre[ok,,drop=FALSE]/size[ok]
  radius <- Reduce(pmax,lapply(corners,function(X) sphere_angle_3d(centre,X[ok,,drop=FALSE])))
  hidden <- rep(FALSE,nrow(centre))
  for(i in seq_len(nrow(planes))) {
    n <- planes[i,1:4]; length <- sqrt(sum(n^2))
    if(length==0) next
    angle <- acos(pmin(1,pmax(-1,drop(centre%*%n)/length)))
    hidden <- hidden|(length*cos(pmax(0,angle-radius))+planes[i,5L]<0)
  }
  out[ok] <- hidden&radius<pi/2
  out
}

spherical_clip_planes_3d <- function(model,extent,pole_radius) {
  den <- if(model=="stereographic") c(0,0,0,-1,1) else c(0,0,0,1,0)
  box <- do.call(rbind,lapply(1:3,function(j) {
    n <- numeric(5); n[j] <- 1
    rbind(extent*den+n,extent*den-n)
  }))
  rbind(box,if(model=="stereographic") c(0,0,0,-1,cos(pole_radius)) else c(0,0,0,1,0))
}

SpaceSpherical3D <- ggplot2::ggproto("SpaceSpherical3D",Space3D,
  name="spherical",charts=c("stereographic","gnomonic","ambient","canonical"),
  models=c("stereographic","gnomonic"),default_model="stereographic",extent=3,pole_radius=spherical_pole_radius_3d(3),fog=NULL,
  to_canonical=function(data,chart) {
    if(chart=="canonical") return(as.matrix(data[paste0(".s",1:4)]))
    P <- as.matrix(data[c("x","y","z")])
    if(chart=="ambient") {
      if(is.null(data$w)) stop("Ambient S^3 input requires the w aesthetic.",call.=FALSE)
      X <- cbind(P,data$w)
      if(any(abs(rowSums(X^2)-1)>1e-8)) stop("Ambient points must lie on the unit three-sphere.",call.=FALSE)
      return(X)
    }
    if(chart=="gnomonic") return(cbind(P,1)/sqrt(1+rowSums(P^2)))
    r <- rowSums(P^2)
    cbind(2*P/(1+r),(r-1)/(1+r))
  },
  from_canonical=function(X,model) cbind(X[,1:3,drop=FALSE],if(model=="stereographic") 1-X[,4L] else X[,4L]),
  distance=function(X,Y) sphere_angle_3d(X,Y),
  geodesic=function(X,Y,s) sphere_slerp_3d(X,Y,s),
  act=function(g,X) X%*%t(check_so4_3d(g)),
  chart_is_projective=function(model) model=="gnomonic",
  projective_action=function(g,model) if(model=="gnomonic") check_so4_3d(g) else NULL,
  projective_canonical=function(H,model) H/sqrt(rowSums(H^2)),
  visible=function(self,X,model,ranges) if(model=="stereographic") X[,4L]<=cos(self$pole_radius) else rep(TRUE,nrow(X)),
  cull=function(self,corners,model,ranges) if(model=="stereographic") spherical_cull_3d(corners,spherical_clip_planes_3d(model,self$extent,self$pole_radius)) else rep(FALSE,nrow(corners[[1L]])),
  style_packet=function(self,packet,context) space_depth_cue_3d(spherical_style_packet_3d(packet,context),context,self$fog,function(X) pmax(0,1-X[,4L]^2)),
  model_ranges=function(self,model,panel_params) stats::setNames(rep(list(c(-self$extent,self$extent)),3L),c("x","y","z")),
  clip_segment=function(self,X,Y,model,ranges) spherical_clip_segment_3d(X,Y,spherical_clip_planes_3d(model,self$extent,self$pole_radius)),
  contains=function(self,X,model,ranges) {
    planes <- spherical_clip_planes_3d(model,self$extent,self$pole_radius)
    apply(sweep(X%*%t(planes[,1:4,drop=FALSE]),2L,planes[,5L],"+"),1L,function(x) all(x>=-1e-12))
  }
)

#' Spherical geometry in stereographic and gnomonic charts
#'
#' Maps the unit three-sphere in four dimensions to three display coordinates.
#' Paths and faces follow shorter great circles through the shared sampler.
#' Ambient inputs map x, y, z and w. Stereographic input is the inverse chart
#' (2p, |p|^2-1)/(1+|p|^2). The display map is `X[1:3]/(1-X[4])`.
#' Gnomonic coordinates are the homogeneous point X itself, (X1:3, X4), read
#' in oriented projective space (Stolfi 1991): X and -X are distinct points, so
#' the chart covers the whole sphere, and the display `X[1:3]/X[4]` shows the
#' hemisphere X4 > 0. Great circles are straight lines and totally geodesic
#' faces are planar, so SO(4) acts linearly.
#' Stereographic coordinates are homogeneous, (X1:3, 1 - X4), so the pole is
#' the point at infinity and box clipping happens before division. Paths are
#' clipped analytically on their great circles against the box planes, which
#' are planes of R^4. Faces are sampled only outside a cap around the pole
#' whose image lies outside twice the box circumradius, and the scene engine
#' clips their triangles to the box in homogeneous coordinates, so fibres and
#' faces through the pole are drawn up to the panel box.
#' @param model,input Display model and input chart.
#' @param extent Positive half-width of the finite display box. Gnomonic
#'   geometry is clipped to the finite box of the hemisphere in front of the
#'   observer.
#' @param inside Use a first-person perspective eye at the gnomonic origin.
#' @param observer Observer point in the input chart, an ambient unit four-vector,
#'   or an SO(4) matrix taking the observer to the origin.
#' @param fog Optional positive inverse-area brightness scale. At each primitive
#'   centre brightness is min(1, fog/sin(d)^2), in linear light.
#' @param ... Arguments to [coord_3d()], including SO(4) isometry matrices
#'   from [rotate_4d()]. These also work in animate_3d(isometry=).
#' @return A Coord3D object.
#' @details In the gnomonic model an observer or isometry is an SO(4) matrix
#'   acting on the homogeneous coordinates (X1:3, X4), applied by the camera
#'   pre-transform as in Weeks (2002). The geometry of the whole sphere is
#'   emitted once, with packet vertices of either sign of w; the scene engine
#'   applies the action and clips in homogeneous coordinates to w >= 0 and the
#'   panel box (Blinn and Newell 1978), so the hemisphere within a quarter
#'   turn of the observer is drawn and a rotation brings the far hemisphere
#'   into view. animate_3d(isometry = ) frames, such as Clifford translations
#'   from [rotate_4d()] with left or right quaternions, only recompile. Inside
#'   views restrict geometry to the observer hemisphere and finite panel box.
#'   Near defaults to sqrt(machine epsilon), and far to the farthest panel-box
#'   corner, in normalised camera units. Azimuth, elevation and roll set
#'   facing. The stereographic model applies the action before packing.
#' @references Johnson (2011). A visualization of the Hopf fibration.
#' <https://nilesjohnson.net/hopf.html>. Obermeyer. Jenn3d.
#' <https://jenn3d.org/>.
#' Weeks (2002). Real-time rendering in curved spaces.
#' \doi{10.1109/MCG.2002.1046633}. Coulon et al. (2022), Section 7.
#' <https://arxiv.org/abs/2010.15801>. Stolfi (1991). Oriented projective
#' geometry. Academic Press. Hart, Francis and Kauffman (1994). Visualizing
#' quaternion rotation. \doi{10.1145/195784.197480}.
#' @examples
#' d <- data.frame(x=c(-1,1),y=.4,z=0)
#' ggplot2::ggplot(d,ggplot2::aes(x,y,z=z))+geom_path_3d()+
#'   coord_spherical_geometry_3d(isometry=rotate_4d("xw",.2))
#' \donttest{
#' d <- data.frame(x=.5,y=c(-.2,.2,.2,-.2),z=c(-.2,-.2,.2,.2))
#' ggplot2::ggplot(d,ggplot2::aes(x,y,z=z))+geom_polygon_3d(fill="steelblue")+
#'   coord_spherical_geometry_3d(inside=TRUE,azimuth=180,elevation=0,fog=.1)
#' }
#' @export
coord_spherical_geometry_3d <- function(model=c("stereographic","gnomonic"),input=model,
                                       extent=3,inside=FALSE,observer=NULL,fog=NULL,...) {
  args <- check_inside_options_3d(inside,fog,list(...))
  if(inside&&missing(model)) model <- "gnomonic"
  model <- match.arg(model); input <- match.arg(input,SpaceSpherical3D$charts)
  if(inside&&model!="gnomonic") stop("Inside spherical views require the gnomonic model.",call.=FALSE)
  extent <- mesh_number_3d(extent,"extent",function(x) is.finite(x)&&x>0,"positive")
  space <- ggplot2::ggproto(NULL,SpaceSpherical3D,extent=extent,pole_radius=spherical_pole_radius_3d(extent),fog=fog)
  if(!is.null(observer)) {
    if(!is.null(args$isometry)) stop("Supply observer or isometry, one action at a time.",call.=FALSE)
    args$isometry <- spherical_observer_3d(observer,space,input)
  }
  coord <- do.call(coord_3d,stats_params_3d(list(geometry=space,model=model,input=input,
    aspect=c(1,1,1),axes=character(),panes=character(),box="none",clip_data=TRUE),args))
  if(inside) inside_coord_3d(coord) else coord
}

hopf_points_3d <- function(lon,lat,t) {
  theta <- (90-lat)*pi/180; phi <- lon*pi/180
  cbind(cos(theta/2)*cos(phi+t),cos(theta/2)*sin(phi+t),sin(theta/2)*cos(t),sin(theta/2)*sin(t))
}

StatHopfFibre3D <- ggplot2::ggproto("StatHopfFibre3D",ggplot2::Stat,
  required_aes=c("lon","lat"),dropped_aes=c("lon","lat"),
  compute_group=function(data,scales,n=64L,what="fibres",radius=.025) {
    if(any(!is.finite(data$lon))||any(!is.finite(data$lat))||any(abs(data$lat)>90)) stop("Hopf longitude and latitude must be finite, with latitude in [-90,90].",call.=FALSE)
    # Base points and fibre paths (radius 0) are drawn in grey25 unless
    # coloured; tubes and tori, like other solids, have no edge colour unless
    # one is given.
    if((what=="base"||(what=="fibres"&&radius==0))&&is.null(data$colour)) data$colour <- "grey25"
    blocks <- lapply(seq_len(nrow(data)),function(i) {
      if(what=="base") {
        out <- data[i,,drop=FALSE]; xyz <- lonlat_xyz_3d(out$lon,out$lat)
        out[c("x","y","z")] <- as.data.frame(xyz); return(out)
      }
      if(what=="torus") {
        if(abs(data$lat[i])==90) stop("A latitude torus requires latitude strictly between -90 and 90.",call.=FALSE)
        grid <- expand.grid(t=seq(0,2*pi,length.out=n+1L)[-1L],phi=seq(0,360,length.out=n+1L)[-1L])
        X <- hopf_points_3d(grid$phi,data$lat[i],grid$t)
        a <- seq_len(n*n); b <- (a-1L)%/%n*n+a%%n+1L; c <- (a+n-1L)%%(n*n)+1L; d <- (b+n-1L)%%(n*n)+1L
        tri <- rbind(cbind(a,b,c),cbind(b,d,c)); index <- as.vector(t(tri))
      } else {X <- hopf_points_3d(data$lon[i],data$lat[i],seq(0,2*pi,length.out=n+1L)); index <- seq_len(nrow(X))}
      out <- data[rep(i,length(index)),,drop=FALSE]
      out[paste0(".s",1:4)] <- as.data.frame(X[index,,drop=FALSE])
      out$x <- out$y <- out$z <- 0
      out$.fibre <- i
      if(what=="torus") out$.face <- rep(seq_len(nrow(tri)),each=3L)
      out
    })
    do.call(rbind,blocks)
  }
)

GeomHopfFibre3D <- ggplot2::ggproto("GeomHopfFibre3D",ggplot2::Geom,
  required_aes=c("x","y","z"),default_aes=local({a <- solid_defaults_3d(); a$size <- 1.5; a$shape <- 19; a}),draw_key=ggplot2::draw_key_polygon)

# The geodesic tube of angular radius r about a great circle X(t) is the
# torus cos(r) X(t) + sin(r) (cos(phi) c + sin(phi) d), with (c, d) an
# orthonormal basis of the orthogonal plane: exact on S^3, and planar
# triangles in a projective chart.
hopf_geodesic_tubes_3d <- function(data,chunks,radius,sides) {
  phi <- 2*pi*(seq_len(sides)-1L)/sides
  blocks <- lapply(chunks,function(rows) {
    X <- as.matrix(data[rows,paste0(".s",1:4)])
    basis <- qr.Q(qr(t(X)),complete=TRUE)[,3:4]
    ring <- cbind(cos(phi),sin(phi))%*%t(basis)
    m <- length(rows)
    i <- rep(seq_len(m-1L),each=sides); j <- rep(seq_len(sides),m-1L); k <- j%%sides+1L
    corners <- rbind(cbind(i,j,i+1L,j,i,k),cbind(i+1L,j,i+1L,k,i,k))
    sample <- as.vector(t(corners[,c(1L,3L,5L)])); around <- as.vector(t(corners[,c(2L,4L,6L)]))
    out <- data[rows[sample],,drop=FALSE]
    out[paste0(".s",1:4)] <- as.data.frame(cos(radius)*X[sample,,drop=FALSE]+sin(radius)*ring[around,,drop=FALSE])
    out
  })
  out <- do.call(rbind,blocks); rownames(out) <- NULL
  out
}

emit_hopf_fibre_3d <- function(data,params,panel_params) {
  if(params$what=="base") return(.emitters_3d[["GeomPoint"]]$emit(data,params,panel_params))
  keys <- interaction(data$group,data$.fibre,if(params$what=="torus") data$.face else 1L,drop=TRUE)
  chunks <- split(seq_len(nrow(data)),keys)
  primitives <- unlist(chunks,use.names=FALSE); counts <- lengths(chunks)
  if(params$what=="torus"||params$radius==0) return(packet_from_primitives_3d(data,primitives,
    rep(if(params$what=="torus") "faces" else "polylines",length(counts)),params,panel_params$panel_id,counts))
  context <- params$.space_context
  if(isTRUE(context$space$chart_is_projective(context$model))) {
    tubes <- hopf_geodesic_tubes_3d(data,chunks,params$radius,params$sides)
    triangles <- nrow(tubes)%/%3L
    return(packet_from_primitives_3d(tubes,seq_len(nrow(tubes)),rep("faces",triangles),params,panel_params$panel_id,rep(3L,triangles)))
  }
  packets <- list()
  for(rows in chunks) {
    X <- space_canonical_3d(data[rows,,drop=FALSE],context)
    for(path in space_path_samples_3d(X,context)) {
      d <- space_attributes_3d(data,cbind(rows[path$segment],rows[path$segment+1L]),cbind(1-path$s,path$s))
      model <- model_points_3d(path$model)
      xyz <- sweep(sweep(model,2L,vapply(context$ranges,diff,numeric(1)),"*"),2L,vapply(context$ranges,`[`,numeric(1),1L),"+")
      d[c("x","y","z")] <- as.data.frame(xyz)
      closed <- max(abs(xyz[1L,]-xyz[nrow(xyz),]))<1e-10
      d <- curve_points_3d(d,closed)
      surface <- sweep_surface_3d(d,rep(params$radius,nrow(d)),rep(0,nrow(d)),sweep_profile_3d(NULL,params$sides,NULL),closed,"none",NULL)
      packets[[length(packets)+1L]] <- emit_model_scene_3d(surface,list(.emitter="GeomStatsSurface3D",shade=TRUE),panel_params,context$ranges,unique(data$.layer))
    }
  }
  if(!length(packets)) return(new_scene_packet(panel_id=panel_params$panel_id))
  packet <- merge_scene_packets(packets,panel_params$panel_id)
  attr(packet,"space_mapped") <- TRUE; attr(packet,"model_space") <- TRUE; packet
}

register_geom_3d(GeomHopfFibre3D,emit_hopf_fibre_3d,positions=character(),
  parameters=list(what="fibres",n=64L,radius=.025,sides=8L),
  space=function(data,params,panel_params) {
    if(params$what=="base") return(space_spec_3d(SpaceEuclidean,"cartesian","cartesian",NULL,1e-3,9L))
    context <- panel_params$space_context
    space <- if(!is.null(context)&&inherits(context$space,"SpaceSpherical3D")) context$space else SpaceSpherical3D
    spec <- space_spec_3d(space,context$model %or3d% "stereographic","canonical",context$isometry,context$tolerance %or3d% 1e-3,context$max_depth %or3d% 9L)
    spec$action <- context$action
    spec
  })

#' Hopf fibres, latitude tori and their spherical base
#'
#' Over colatitude theta and longitude phi, samples the complex pair
#' (cos(theta/2) exp(i(phi+t)), sin(theta/2) exp(it)). The Hopf map
#' (2 z1 conjugate(z2), |z1|^2-|z2|^2) is constant along each fibre.
#' Latitude zero gives the Clifford torus. Tubes use the shared rotation
#' minimising sweep after geodesic sampling and finite-box clipping.
#' Use what="base" in a second plot with coord_3d() and the same colour mapping
#' to display matching points on the base two-sphere.
#' @inheritParams stat_parametric_3d
#' @param what Fibres, a full torus for each latitude, or points on the base sphere.
#' @param n Number of angular intervals per fibre or torus direction.
#' @param radius Tube radius in display-model units; zero draws paths. In the
#'   gnomonic model tubes are geodesic tubes of angular radius `radius`, which
#'   stay exact under observer motion.
#' @param sides Number of tube sides.
#' @return A registered 3D layer; lon and lat are in degrees.
#' @references Johnson (2011). Hopf fibration production notes.
#' <https://nilesjohnson.net/hopf-production.html>.
#' @examples
#' d <- data.frame(lon=c(0,120,240),lat=0,id=factor(1:3))
#' p <- ggplot2::ggplot(d,ggplot2::aes(lon=lon,lat=lat,fill=id))+
#'   stat_hopf_fibre_3d(n=16,sides=4)+coord_spherical_geometry_3d()
#' \donttest{
#' p
#' d <- data.frame(lon=seq(0,300,by=60),lat=0,id=factor(1:6))
#' ggplot2::ggplot(d,ggplot2::aes(lon=lon,lat=lat,fill=id))+
#'   stat_hopf_fibre_3d(n=24)+coord_spherical_geometry_3d()
#' ggplot2::ggplot(d,ggplot2::aes(lon=lon,lat=lat,colour=id))+
#'   stat_hopf_fibre_3d(what="base",size=3)+
#'   geom_sphere_3d(data=data.frame(x=0,y=0,z=0),
#'     mapping=ggplot2::aes(x,y,z=z),inherit.aes=FALSE,
#'     radius=.98,fill="grey90",colour=NA)+coord_3d()
#' }
#' @export
stat_hopf_fibre_3d <- function(mapping=NULL,data=NULL,position="identity",...,what=c("fibres","torus","base"),
                              n=64L,radius=.025,sides=8L,na.rm=FALSE,show.legend=NA,inherit.aes=TRUE) {
  what <- match.arg(what); n <- mesh_count_3d(n,"n",4L); sides <- mesh_count_3d(sides,"sides",3L)
  radius <- mesh_number_3d(radius,"radius",function(x) is.finite(x)&&x>=0,"nonnegative")
  make_layer_3d(GeomHopfFibre3D,mapping,data,StatHopfFibre3D,position,
    stats_params_3d(list(what=what,n=n,radius=radius,sides=sides,shade=TRUE,na.rm=na.rm),list(...)),show.legend,inherit.aes)
}
