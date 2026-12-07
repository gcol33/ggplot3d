#pragma once
#include "../scene/wire.h"
#include "../scene/clipping.h"
#include "../shade/shade.h"
#include "../scene/quadric.h"
#include "parallel.h"
#include <chrono>

namespace ggplot3d { namespace raster {
using namespace engine;
using Clock = std::chrono::steady_clock;
static inline double seconds(Clock::time_point start) {
  return std::chrono::duration<double>(Clock::now()-start).count();
}
struct Screen { double x, y, depth; };
struct Item {
  Index kind, row, offset, count;
  double path_start = 0;
  int geometry = 0;
  bool cap_start = true, cap_end = true;
  // Screen direction (mm) of the line along which a polyline end is cut,
  // NaN for an ordinary cap.
  std::array<double,2> cut_start{{NAN,NAN}}, cut_end{{NAN,NAN}};
};
// Quadric items (kind 5) cover the screen bounds of one quadric, near side
// (geometry 0) or far side (geometry 1); their samples cast rays.
// Interpolated corner attributes at a face vertex: the unit model-space
// normal, the linear-light colour and the texture coordinates, each NaN
// where not supplied.
struct Shading {
  Vec3 normal{NAN, NAN, NAN}, colour{NAN, NAN, NAN}, position{NAN, NAN, NAN};
  std::array<double, 2> uv{NAN, NAN};
};
// Optional corner columns of the packet, NaN for NA: normal_x/y/z,
// red/green/blue and u/v.
struct CornerAttributes {
  std::array<std::vector<double>, 8> columns;
  bool normals = false, colours = false, uvs = false;
  bool any() const {return normals || colours || uvs;}
};
struct Scene {
  ScenePacket packet;
  Projection projection;
  RayFrame rays;
  PrimitiveTable quadric_table;
  std::vector<QuadricShape> quadrics;
  std::vector<Screen> vertices;
  std::vector<Item> items;
  std::vector<Vec3> normals;
  // Model-space centroid of each drawn face, NaN for faces not drawn.
  std::vector<Vec3> centres;
  CornerAttributes corner;
  // Per vertex of the prepared face items; empty without corner attributes.
  std::vector<Shading> shading;
  std::vector<std::array<double,2>> accessibility;
  Scene(ScenePacket p, const Camera& c, const Viewport& v)
    : packet(std::move(p)), projection(c,v), rays(projection), quadric_table(quadric_primitives(packet.quadrics)) {}
  Scene(const Scene&) = delete;
  Scene& operator=(const Scene&) = delete;
  const PrimitiveTable& table(int kind) const {
    const PrimitiveTable* tables[] = {&packet.faces,&packet.polylines,&packet.markers,&packet.text,&quadric_table};
    return *tables[kind-1];
  }
  // The visible hit of a quadric item at a canvas point in millimetres.
  QuadricHit quadric_hit(const Item& item, double x, double y, Ray* ray = nullptr) const {
    const Ray r = rays.ray(x/projection.viewport.width_mm, y/projection.viewport.height_mm);
    if (ray) *ray = r;
    return quadric_visible_hit(quadrics[item.row], projection, r, item.geometry == 1);
  }
  Screen project(const Vertex& v) const {
    auto c=projection.camera_point(dehomogenised(v).xyz); auto xy=projection.npc(c);
    return {xy[0]*projection.viewport.width_mm,xy[1]*projection.viewport.height_mm,c[2]};
  }
  void append(int kind, Index row, const Polygon& polygon, double start=0) {
    items.push_back({kind,row,static_cast<Index>(vertices.size()),static_cast<Index>(polygon.size()),start});
    const std::size_t first=vertices.size();
    for(const auto& v:polygon) vertices.push_back(project(v));
    if(kind==1) {
      Vec3 centre{0,0,0};
      for(const auto& v:polygon) for(int k=0;k<3;++k) centre[k]+=v.xyz[k]*projection.resolved.model_scale[k]/polygon.size();
      centres[row]=centre;
    }
    if(corner.any()) {
      shading.resize(vertices.size());
      if(kind==1) for(std::size_t j=0;j<polygon.size();++j) shading[first+j]=interpolate_shading(polygon[j]);
    }
  }
  // Each attribute is sum weight * w * value over the source corners (the
  // weights of a dehomogenised vertex), NaN when a contributing corner lacks it.
  std::vector<double> corner_w;
  Shading interpolate_shading(const Vertex& v) const {
    Shading out;
    for(int k=0;k<3;++k) out.position[k]=v.xyz[k]*projection.resolved.model_scale[k];
    std::array<double,8> value{0,0,0,0,0,0,0,0};
    for(int k=0;k<8;++k) {
      const auto& column=corner.columns[k];
      if(column.empty()) {value[k]=NAN;continue;}
      for(const auto& weight:v.weights) value[k]+=weight.second*corner_w[weight.first]*column[weight.first];
    }
    if(corner.normals && std::isfinite(value[0]+value[1]+value[2])) {
      Vec3 n{value[0]/projection.resolved.model_scale[0],value[1]/projection.resolved.model_scale[1],value[2]/projection.resolved.model_scale[2]};
      double length=std::sqrt(dot(n,n));
      if(length>0) out.normal={n[0]/length,n[1]/length,n[2]/length};
    }
    if(corner.colours && std::isfinite(value[3]+value[4]+value[5])) out.colour={value[3],value[4],value[5]};
    if(corner.uvs && std::isfinite(value[6]+value[7])) out.uv={value[6],value[7]};
    return out;
  }
  void join(Index row,const Screen& a,const Screen& b,const Screen& c,double distance) {
    const auto& line=packet.polylines;
    double radius=line.width_mm[row]*.5;
    double ax=b.x-a.x,ay=b.y-a.y,bx=c.x-b.x,by=c.y-b.y;
    double al=std::hypot(ax,ay),bl=std::hypot(bx,by);
    if(al==0 || bl==0 || radius==0) return;
    ax/=al;ay/=al;bx/=bl;by/=bl;
    double turn=ax*by-ay*bx;
    if(std::abs(turn)<=64*std::numeric_limits<double>::epsilon()) return;
    Item item{2,row,static_cast<Index>(vertices.size()),1,distance};
    item.geometry=line.join[row]==0 ? 2:1;
    vertices.push_back(b);
    if(item.geometry==1) {
      double side=turn>0 ? 1:-1;
      Screen p{b.x+side*ay*radius,b.y-side*ax*radius,b.depth};
      Screen q{b.x+side*by*radius,b.y-side*bx*radius,b.depth};
      vertices.push_back(p);
      double denominator=1+ax*bx+ay*by;
      if(line.join[row]==1 && denominator>0) {
        Screen tip{b.x+side*(ay+by)*radius/denominator,b.y-side*(ax+bx)*radius/denominator,b.depth};
        if(std::hypot(tip.x-b.x,tip.y-b.y)<=line.mitre_limit[row]*radius) vertices.push_back(tip);
      }
      vertices.push_back(q);
      item.count=static_cast<Index>(vertices.size())-item.offset;
    }
    items.push_back(item);
    if(corner.any()) shading.resize(vertices.size());
  }
};

static inline void prepare_geometry(Scene& scene, int threads) {
  const auto& p=scene.projection;
  auto planes=clipping_planes(p);
  const std::size_t slab_begin=p.camera.clip_data ? 6:0;
  const std::size_t centre_end=planes.size()-(p.camera.clip ? 4:0);
  const auto points=homogeneous_points(scene.packet.vertices,p);
  scene.normals.resize(scene.packet.faces.count.size());
  scene.centres.assign(scene.packet.faces.count.size(),Vec3{NAN,NAN,NAN});
  // The corners of a row as a homogeneous ring; face corners carry their
  // corner weights when corner attributes are present.
  auto ring=[&](int kind,Index row) {
    const auto& table=scene.table(kind);
    Polygon polygon; polygon.reserve(table.count[row]);
    const bool weighted=kind==1 && scene.corner.any();
    for(Index j=0;j<table.count[row];++j) {
      Index corner=table.offset[row]+j;
      if(weighted) polygon.push_back(corner_vertex(points,corner,scene.packet.corners.vertex[corner]));
      else {
        const auto& x=points[scene.packet.corners.vertex[corner]];
        polygon.push_back({{x[0],x[1],x[2]},{},x[3]});
      }
    }
    return polygon;
  };
  // Face `row`: sets its normal and clips its ring; false when nothing of it
  // remains. Touches only row `row` of the scene, so faces run in parallel.
  auto clip_face=[&](Index row,Polygon& polygon) {
    // A face through infinity takes its normal from its clipped ring.
    const bool unbounded=outside_chart(polygon);
    if(!unbounded) {
      // Division by w = 1 changes nothing, so affine rings need no copy.
      bool affine=true;
      for(const auto& v:polygon) affine=affine && v.w==1;
      if(affine) scene.normals[row]=face_normal(polygon,p);
      else {
        Polygon chart=polygon;
        dehomogenise(chart);
        scene.normals[row]=face_normal(chart,p);
      }
    }
    bool outside=false,clipped=false;
    for(const auto& plane:planes) for(const auto& v:polygon)
      outside=outside || signed_distance(plane,v)<0;
    if(outside) polygon=clip_polygon(std::move(polygon),planes,clipped);
    if(polygon.size()<3) return false;
    dehomogenise(polygon);
    if(unbounded) {
      bool degenerate=false;
      scene.normals[row]=face_normal(polygon,p,&degenerate);
      if(degenerate) return false;
    }
    return true;
  };
  {
    // Faces are clipped in blocks on `threads` workers, then appended in row
    // order.
    const auto& table=scene.table(1);
    const Index n=static_cast<Index>(table.count.size()), block=4096;
    const int tiles=static_cast<int>((n+block-1)/block);
    std::vector<Polygon> rings(n);
    std::vector<char> keep(n,0);
    parallel_tiles(tiles,thread_count(threads,tiles),[&](int,int tile) {
      const Index end=std::min<Index>(n,(tile+1)*block);
      for(Index row=static_cast<Index>(tile)*block;row<end;++row) {
        if(table.opacity[row]==0) continue;
        Polygon polygon=ring(1,row);
        if(clip_face(row,polygon)) {rings[row]=std::move(polygon); keep[row]=1;}
      }
    });
    for(Index row=0;row<n;++row) if(keep[row]) {scene.append(1,row,rings[row]); Polygon().swap(rings[row]);}
  }
  for(int kind=2;kind<=4;++kind) {
    const auto& table=scene.table(kind);
    for(Index row=0;row<static_cast<Index>(table.count.size());++row) {
      if(row%4096==0) Rcpp::checkUserInterrupt();
      if(table.opacity[row]==0) continue;
      Polygon polygon=ring(kind,row);
      if(kind==2) {
        double cumulative=0;
        for(std::size_t j=1;j<polygon.size();++j) {
          const auto& a=polygon[j-1]; const auto& b=polygon[j];
          auto range=clip_segment_range(a,b,planes,0,centre_end);
          auto slab=clip_segment_range(a,b,planes,slab_begin,slab_begin+2);
          if(slab.first<=slab.second && (!(interpolate(a,b,slab.first).w>0) || !(interpolate(a,b,slab.second).w>0)))
            slab=range;
          if(slab.first>slab.second) continue;
          Screen origin=scene.project(interpolate(a,b,slab.first));
          Screen end=scene.project(interpolate(a,b,slab.second));
          double length=std::hypot(end.x-origin.x,end.y-origin.y);
          if(range.first<=range.second) {
            Polygon segment{interpolate(a,b,range.first),interpolate(a,b,range.second)};
            auto first=scene.project(segment[0]);
            scene.append(kind,row,segment,cumulative+std::hypot(first.x-origin.x,first.y-origin.y));
            Item& item=scene.items.back();
            item.cap_start=j==1 && range.first==0;
            item.cap_end=j+1==polygon.size() && range.second==1;
            const auto& line=scene.packet.polylines;
            auto cut=[&](Index vertex,const Vertex& end,std::array<double,2>& out) {
              if(vertex<0) return;
              const Point4& x=points[vertex];
              Screen a=scene.project(end),b=scene.project(Vertex{{x[0],x[1],x[2]},{},x[3]});
              if(std::isfinite(b.x) && std::isfinite(b.y) && (b.x!=a.x || b.y!=a.y)) out={b.x-a.x,b.y-a.y};
            };
            if(item.cap_start) cut(line.cut_start[row],a,item.cut_start);
            if(item.cap_end) cut(line.cut_end[row],b,item.cut_end);
            if(j+1<polygon.size() && range.second==1) {
              auto next=clip_segment_range(b,polygon[j+1],planes,0,centre_end);
              if(next.first==0 && next.second>0) scene.join(row,first,scene.project(segment[1]),
                scene.project(interpolate(b,polygon[j+1],next.second)),cumulative+length);
            }
          }
          cumulative+=length;
        }
      } else {
        bool visible=true;
        for(std::size_t j=0;j<centre_end;++j) visible=visible && signed_distance(planes[j],polygon[0])>=0;
        if(visible) scene.append(kind,row,polygon);
      }
    }
  }
  const auto& q=scene.packet.quadrics;
  for(Index row=0;row<static_cast<Index>(q.kind.size());++row) {
    scene.quadrics.push_back(quadric_shape(q,row,p.camera.pre));
    if(q.opacity[row]==0) continue;
    const QuadricShape& shape=scene.quadrics.back();
    std::array<double,4> b{R_PosInf,R_PosInf,R_NegInf,R_NegInf};
    double nearest=R_PosInf;
    bool bounded=true;
    for(const auto& corner:quadric_corners(shape)) {
      const Point4 x=transform_point(shape.to_box,corner);
      std::array<double,2> xy;
      if(!quadric_screen_mm(p,x,xy)) {bounded=false;break;}
      b={std::min(b[0],xy[0]),std::min(b[1],xy[1]),std::max(b[2],xy[0]),std::max(b[3],xy[1])};
      nearest=std::min(nearest,p.camera_point({x[0]/x[3],x[1]/x[3],x[2]/x[3]})[2]);
    }
    if(!bounded) {
      // The image reaches the eye plane: every sample of the viewport may see it.
      b={0,0,p.viewport.width_mm,p.viewport.height_mm};
      nearest=p.resolved.near;
    }
    const bool back=quadric_shows_back(shape,p,q.opacity[row]);
    for(int side=0;side<(back ? 2:1);++side) {
      Item item{5,row,static_cast<Index>(scene.vertices.size()),4};
      item.geometry=side;
      for(auto xy:{std::array<double,2>{b[0],b[1]},{b[2],b[1]},{b[2],b[3]},{b[0],b[3]}})
        scene.vertices.push_back({xy[0],xy[1],nearest});
      scene.items.push_back(item);
    }
  }
}

// Corner colours are encoded sRGB channels, decoded here to linear light.
static inline void read_corner_attributes(Scene& scene, const Rcpp::List& packet) {
  Rcpp::List corners=packet["corners"];
  const char* names[]={"normal_x","normal_y","normal_z","red","green","blue","u","v"};
  auto& c=scene.corner;
  for(int k=0;k<8;++k) if(corners.containsElementNamed(names[k])) {
    Rcpp::NumericVector x=corners[names[k]];
    c.columns[k].resize(x.size());
    for(R_xlen_t i=0;i<x.size();++i) {
      double v=Rcpp::NumericVector::is_na(x[i]) ? NAN:x[i];
      if(k>=3 && k<6 && std::isfinite(v)) v=v<=0.04045 ? v/12.92:std::pow((v+0.055)/1.055,2.4);
      c.columns[k][i]=v;
    }
  }
  c.normals=!c.columns[0].empty() && !c.columns[1].empty() && !c.columns[2].empty();
  c.colours=!c.columns[3].empty() && !c.columns[4].empty() && !c.columns[5].empty();
  if(!c.normals) for(int k=0;k<3;++k) c.columns[k].clear();
  c.uvs=!c.columns[6].empty() && !c.columns[7].empty();
  if(!c.colours) for(int k=3;k<6;++k) c.columns[k].clear();
  if(!c.uvs) for(int k=6;k<8;++k) c.columns[k].clear();
  if(!c.any()) return;
  const auto points=homogeneous_points(scene.packet.vertices,scene.projection);
  scene.corner_w.resize(scene.packet.corners.vertex.size());
  for(std::size_t i=0;i<scene.corner_w.size();++i) scene.corner_w[i]=points[scene.packet.corners.vertex[i]][3];
}

static inline Rcpp::List prepare(Rcpp::List packet, Rcpp::List camera, Rcpp::List viewport, int threads) {
  auto start=Clock::now();
  Viewport v{Rcpp::as<double>(viewport["width_mm"]),Rcpp::as<double>(viewport["height_mm"]),Rcpp::as<double>(viewport["dpi"])};
  require(std::isfinite(v.width_mm) && std::isfinite(v.height_mm) && std::isfinite(v.dpi) &&
          v.width_mm>0 && v.height_mm>0 && v.dpi>0,"invalid raster viewport");
  Rcpp::XPtr<Scene> scene(new Scene(read_packet(packet),read_camera(camera),v),true);
  read_corner_attributes(*scene,packet);
  prepare_geometry(*scene,threads);
  Rcpp::NumericMatrix normals(scene->normals.size(),3),centres(scene->centres.size(),3);
  for(std::size_t i=0;i<scene->normals.size();++i) for(int k=0;k<3;++k) {
    normals(i,k)=scene->normals[i][k];
    centres(i,k)=std::isfinite(scene->centres[i][k]) ? scene->centres[i][k]:NA_REAL;
  }
  const auto& c=scene->projection.resolved;
  return Rcpp::List::create(Rcpp::Named("pointer")=scene,Rcpp::Named("normals")=normals,Rcpp::Named("centres")=centres,
    Rcpp::Named("camera")=Rcpp::List::create(Rcpp::Named("right")=c.right,Rcpp::Named("up")=c.up,
      Rcpp::Named("forward")=c.forward,Rcpp::Named("ray")=c.ray,Rcpp::Named("model_scale")=c.model_scale,Rcpp::Named("tolerance")=c.tolerance,
      Rcpp::Named("eye")=c.eye,Rcpp::Named("distance")=c.distance,
      Rcpp::Named("perspective")=scene->projection.camera.perspective),
    Rcpp::Named("engine_seconds")=seconds(start));
}
} }
