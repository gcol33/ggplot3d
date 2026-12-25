#pragma once
#include "../scene/parallel.h"
#include <Rcpp.h>
#include <R_ext/Utils.h>
#include <atomic>
#include <mutex>
#include <string>
#include <thread>
#include <vector>

namespace ggplot3d { namespace raster {
using namespace engine;

static inline void check_interrupt(void*) {R_CheckUserInterrupt();}
static inline bool interrupt_pending() {return R_ToplevelExec(check_interrupt,nullptr)==FALSE;}

// Runs every tile once on `threads` workers. Workers never call the R API;
// the calling thread takes tiles too and polls for user interrupts.
template<class Work>
static inline void parallel_tiles(int tiles,int threads,Work work) {
  std::atomic<int> next(0); std::atomic<bool> stop(false);
  std::mutex mutex; std::string failure;
  auto run=[&](int worker,bool main) {
    for(;;) {
      if(stop.load()) return;
      int tile=next.fetch_add(1);
      if(tile>=tiles) return;
      std::string message;
      if(!run_guarded([&]() {work(worker,tile);},message)) {
        std::lock_guard<std::mutex> lock(mutex);if(failure.empty()) failure=message;stop=true;return;
      }
      if(main && interrupt_pending()) {stop=true;std::lock_guard<std::mutex> lock(mutex);if(failure.empty()) failure="\x01";return;}
    }
  };
  std::vector<std::thread> pool;
  for(int t=1;t<threads;++t) pool.emplace_back(run,t,false);
  run(0,true);
  for(auto& t:pool) t.join();
  if(failure=="\x01") throw Rcpp::internal::InterruptedException();
  require(failure.empty(),failure);
}

static inline int thread_count(int requested,int tiles) {
  int threads=requested>0 ? requested:static_cast<int>(std::max(1u,std::thread::hardware_concurrency()));
  return std::max(1,std::min(threads,tiles));
}

} }
