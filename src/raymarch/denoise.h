#pragma once
#include "sampler.h"

namespace ggplot3d { namespace raymarch {
struct FilterImage {
  int width=0,height=0,channels=0;std::vector<double> data;
  FilterImage()=default;
  FilterImage(int w,int h,int c):width(w),height(h),channels(c),data(std::size_t(w)*h*c){}
  int size()const{return width*height;}
  double& at(int i,int c){return data[std::size_t(i)*channels+c];}
  double at(int i,int c)const{return data[std::size_t(i)*channels+c];}
};
inline FilterImage image_mean(const FilterImage& a,const FilterImage& b) {
  FilterImage out=a;for(std::size_t i=0;i<a.data.size();++i)out.data[i]=(a.data[i]+b.data[i])*.5;return out;
}
inline FilterImage half_variance(const FilterImage& a,const FilterImage& b) {
  FilterImage out=a;for(std::size_t i=0;i<a.data.size();++i){double d=a.data[i]-b.data[i];out.data[i]=d*d*.25;}return out;
}
// Patch weights between centre pixels p and neighbours q = p + (dx, dy) in a
// (2 radius + 1)^2 window, with patch distances summed by one summed-area
// table per displacement. Pixels are column major (p = y + h x). The strip
// [x0, x1) holds the centres, or with `gather` the neighbours, so a caller
// working on one strip writes only to pixels of that strip.
template<class Function> inline void nlm_weights(const FilterImage& guide,const FilterImage& variance,int patch,int radius,double bandwidth,Function apply,int x0,int x1,bool gather=false) {
  int w=guide.width,h=guide.height,c=guide.channels;std::vector<double> integral;
  for(int dx=-radius;dx<=radius;++dx)for(int dy=-radius;dy<=radius;++dy){
    int c0=std::max(gather ? x0-dx:x0,std::max(0,-dx)),c1=std::min(gather ? x1-dx:x1,std::min(w,w-dx));if(c0>=c1)continue;
    int left=std::max(0,c0-patch),right=std::min(w,c1+patch);integral.assign(std::size_t(right-left+1)*(h+1),0);
    for(int x=left;x<right;++x)for(int y=0;y<h;++y){int qx=std::clamp(x+dx,0,w-1),qy=std::clamp(y+dy,0,h-1),p=y+h*x,q=qy+h*qx;double d=0;
      for(int k=0;k<c;++k){double delta=guide.at(p,k)-guide.at(q,k),vp=variance.at(p,k),vq=variance.at(q,k);
        d+=(delta*delta-vp-std::min(vp,vq))/(1e-12+bandwidth*bandwidth*(vp+vq));}
      int a=(x-left+1)*(h+1)+y+1;integral[a]=d/c+integral[a-1]+integral[a-h-1]-integral[a-h-2];}
    for(int x=c0;x<c1;++x)for(int y=std::max(0,-dy);y<std::min(h,h-dy);++y){
      int px0=std::max(0,x-patch),px1=std::min(w,x+patch+1),py0=std::max(0,y-patch),py1=std::min(h,y+patch+1);
      double distance=(integral[(px1-left)*(h+1)+py1]-integral[(px0-left)*(h+1)+py1]-integral[(px1-left)*(h+1)+py0]+integral[(px0-left)*(h+1)+py0])/((px1-px0)*(py1-py0));
      apply(y+h*x,y+dy+h*(x+dx),std::exp(-std::max(0.0,distance)));}
  }
}
// Runs body(x0, x1) over strips of whole columns, in parallel; each strip
// writes only its own pixels, so the result does not depend on `threads`.
template<class Body> inline void column_strips(int width,int height,int threads,Body body) {
  int columns=std::max(1,4096/std::max(1,height)),strips=(width+columns-1)/columns;
  engine::parallel_blocks(strips,std::max(1,threads),[&](std::size_t s){int x0=int(s)*columns;body(x0,std::min(width,x0+columns));});
}
inline FilterImage nlmeans(const FilterImage& input,const FilterImage& guide,const FilterImage& variance,int patch,int radius,double k,int threads) {
  FilterImage out(input.width,input.height,input.channels);std::vector<double> weight(input.size());
  column_strips(input.width,input.height,threads,[&](int x0,int x1){
    nlm_weights(guide,variance,patch,radius,k,[&](int p,int q,double w){weight[p]+=w;for(int c=0;c<input.channels;++c)out.at(p,c)+=w*input.at(q,c);},x0,x1);});
  for(int p=0;p<input.size();++p)for(int c=0;c<input.channels;++c)out.at(p,c)/=weight[p];
  return out;
}
inline std::array<double,10> regression_row(const FilterImage& features,int centre,int q) {
  std::array<double,10> row{1,double(q/features.height-centre/features.height)/9,double(q%features.height-centre%features.height)/9};
  for(int k=0;k<7;++k)row[k+3]=features.at(q,k)-features.at(centre,k);
  return row;
}
// Cholesky with feature-scaled regularisation keeps constant features well posed.
inline void regression_solve(std::array<double,100>& a,std::array<double,30>& b) {
  double scale[10];for(int j=0;j<10;++j)scale[j]=std::sqrt(std::max(a[j*10+j],1e-20));
  for(int j=0;j<10;++j){for(int k=0;k<10;++k)a[j*10+k]/=scale[j]*scale[k];for(int c=0;c<3;++c)b[j*3+c]/=scale[j];a[j*10+j]+=j==0 ? 1e-12:1e-6;}
  for(int j=0;j<10;++j)for(int k=0;k<=j;++k){double value=a[j*10+k];for(int i=0;i<k;++i)value-=a[j*10+i]*a[k*10+i];a[j*10+k]=j==k ? std::sqrt(std::max(value,1e-12)):value/a[k*10+k];}
  for(int c=0;c<3;++c){for(int j=0;j<10;++j){for(int k=0;k<j;++k)b[j*3+c]-=a[j*10+k]*b[k*3+c];b[j*3+c]/=a[j*10+j];}
    for(int j=9;j>=0;--j){for(int k=j+1;k<10;++k)b[j*3+c]-=a[k*10+j]*b[k*3+c];b[j*3+c]/=a[j*10+j];}}
  for(int j=0;j<10;++j)for(int c=0;c<3;++c)b[j*3+c]/=scale[j];
}
// Each pixel p fits a weighted first-order model of colour in pixel offset
// and features over its window; every q in that window then averages the
// predictions of the models whose windows contain it, with the same weights.
inline FilterImage collaborative_regression(const FilterImage& colour,const FilterImage& features,const FilterImage& variance,double bandwidth,int threads) {
  int n=colour.size(),h=colour.height;FilterImage out(colour.width,h,3);std::vector<double> weights(n);
  std::vector<std::array<double,30>> model(n);
  column_strips(colour.width,h,threads,[&](int x0,int x1){
    int begin=x0*h;std::vector<std::array<double,100>> a((x1-x0)*h);
    for(int p=begin;p<x1*h;++p)model[p].fill(0);
    nlm_weights(colour,variance,3,9,bandwidth,[&](int p,int q,double w){if(w<1e-10)return;
      auto x=regression_row(features,p,q);auto& aa=a[p-begin];auto& bb=model[p];
      for(int j=0;j<10;++j){for(int k=0;k<=j;++k)aa[j*10+k]+=w*x[j]*x[k];for(int c=0;c<3;++c)bb[j*3+c]+=w*x[j]*colour.at(q,c);}},x0,x1);
    for(int p=begin;p<x1*h;++p){auto& aa=a[p-begin];for(int j=0;j<10;++j)for(int k=0;k<j;++k)aa[k*10+j]=aa[j*10+k];regression_solve(aa,model[p]);}});
  Rcpp::checkUserInterrupt();
  column_strips(colour.width,h,threads,[&](int x0,int x1){
    nlm_weights(colour,variance,3,9,bandwidth,[&](int p,int q,double w){if(w<1e-10)return;auto x=regression_row(features,p,q);weights[q]+=w;
      for(int c=0;c<3;++c){double fit=0;for(int j=0;j<10;++j)fit+=x[j]*model[p][j*3+c];out.at(q,c)+=w*fit;}},x0,x1,true);});
  for(int p=0;p<n;++p)for(int c=0;c<3;++c)out.at(p,c)=weights[p]>0 ? out.at(p,c)/weights[p]:colour.at(p,c);
  return out;
}
inline FilterImage nfor(const FilterImage& colourA,const FilterImage& colourB,const FilterImage& featureA,const FilterImage& featureB,int threads) {
  auto colour=image_mean(colourA,colourB),cv=half_variance(colourA,colourB),fv=half_variance(featureA,featureB);
  auto twice=[](FilterImage image){for(double& v:image.data)v*=2;return image;};
  FilterImage fa=featureA,fb=featureB;
  for(int k=0;k<7;++k){FilterImage a(colour.width,colour.height,1),b=a,var=a;
    for(int p=0;p<a.size();++p){a.at(p,0)=featureA.at(p,k);b.at(p,0)=featureB.at(p,k);var.at(p,0)=2*fv.at(p,k);}
    auto filteredA=nlmeans(a,b,var,3,5,.5,threads),filteredB=nlmeans(b,a,var,3,5,.5,threads);
    for(int p=0;p<a.size();++p){fa.at(p,k)=filteredA.at(p,0);fb.at(p,k)=filteredB.at(p,0);}}
  std::array<FilterImage,2> a,b,mse;
  for(int k=0;k<2;++k){a[k]=collaborative_regression(colourA,fb,twice(cv),k==0 ? .5:1,threads);b[k]=collaborative_regression(colourB,fa,twice(cv),k==0 ? .5:1,threads);
    FilterImage error=colour;for(std::size_t i=0;i<error.data.size();++i){double da=colourB.data[i]-a[k].data[i],db=colourA.data[i]-b[k].data[i],d=a[k].data[i]-b[k].data[i];
      error.data[i]=.5*(da*da+db*db)-2*cv.data[i]-.25*d*d;}mse[k]=nlmeans(error,colour,cv,1,9,1,threads);}
  FilterImage select=colour;for(int p=0;p<select.size();++p){double ea=0,eb=0;for(int k=0;k<3;++k){ea+=mse[0].at(p,k);eb+=mse[1].at(p,k);}for(int k=0;k<3;++k)select.at(p,k)=ea<=eb ? 1:0;}
  select=nlmeans(select,colour,cv,1,9,1,threads);FilterImage ra=colour,rb=colour;
  for(std::size_t i=0;i<ra.data.size();++i){double w=select.data[i];ra.data[i]=a[0].data[i]*w+a[1].data[i]*(1-w);rb.data[i]=b[0].data[i]*w+b[1].data[i]*(1-w);}
  auto ff=image_mean(fa,fb),ffv=half_variance(fa,fb);
  for(int k=0;k<7;++k){FilterImage v(colour.width,colour.height,1),var=v;for(int p=0;p<v.size();++p){v.at(p,0)=ff.at(p,k);var.at(p,0)=ffv.at(p,k);}
    auto filtered=nlmeans(v,v,var,3,2,.5,threads);for(int p=0;p<v.size();++p)ff.at(p,k)=filtered.at(p,0);}
  return collaborative_regression(image_mean(ra,rb),ff,half_variance(ra,rb),1,threads);
}
} }
