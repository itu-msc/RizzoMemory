#define _POSIX_C_SOURCE 200809L
#include "phase.h"
#include "driver-common.h"
#include <signal.h>
#include <time.h>
static volatile sig_atomic_t in_core;
static volatile sig_atomic_t hits[PHASES];
static volatile sig_atomic_t total_hits;
static void tick(int sig) {
    (void)sig;
    if (in_core) { ++hits[phase_current]; ++total_hits; }
}
static timer_t timer;
static void start_timer(long us) {
    struct sigaction sa = {0};
    sa.sa_handler = tick;
    sigemptyset(&sa.sa_mask);
    CHECK(sigaction(SIGUSR1,&sa,NULL)==0);
    struct sigevent sev = {0};
    sev.sigev_notify = SIGEV_SIGNAL;
    sev.sigev_signo = SIGUSR1;
    CHECK(timer_create(CLOCK_THREAD_CPUTIME_ID,&sev,&timer)==0);
    struct itimerspec spec = {0};
    spec.it_interval.tv_sec=us/1000000;
    spec.it_interval.tv_nsec=(us%1000000)*1000;
    spec.it_value=spec.it_interval;
    CHECK(timer_settime(timer,0,&spec,NULL)==0);
}
static void run_trace(batch_t *trace,int n,bool verify,bool time_it,uint64_t *total) {
    for (int i=0;i<n;i++) {
        batch_t *b=&trace[i];
        memcpy(sheet_tx_data(),b->edits,(size_t)b->count*ACTION_WIDTH*sizeof(int32_t));
        uint64_t start=time_it?now_ns():0;
        in_core=1;
        int effective=sheet_apply(b->count);
        in_core=0;
        if(time_it) *total+=now_ns()-start;
        CHECK(effective==b->effective);
        if(verify) check_cells(b->expected);
    }
}
int main(int argc,char **argv) {
    CHECK(argc==2 || argc==5);
    bool verify = !strcmp(argv[1],"verify");
    CHECK(verify || (!strcmp(argv[1],"time") && argc==5));
    CHECK(verify || (getenv("CONTINUATION_QUIET_WINDOW") && !strcmp(getenv("CONTINUATION_QUIET_WINDOW"),"confirmed")));
    int reps=verify?1:atoi(argv[2]), samples=verify?1:atoi(argv[3]);
    long us=verify?0:atol(argv[4]);
    CHECK(reps>0 && samples>0 && us>=0);
#if PHASE_MODE != 1
    CHECK(us==0);
#endif
    rows=read_word(); CHECK(rows>0 && rows<=MAX_ROWS);
    words=(size_t)rows*COLUMN_COUNT;
    int n=read_word(); CHECK(n>0);
    int32_t *initial=read_cells();
    batch_t *trace=read_batches(n);
    int r=read_word(); batch_t *reset=read_batches(r); CHECK(fgetc(stdin)==EOF);
    CHECK(sheet_start(rows)); check_cells(initial);
    uint64_t unused=0;
    printf("{\"scheduler\":%d,\"flags\":%d,",sheet_scheduler_mode(),sheet_experiment_flags());
    if(verify) {
        memset(phase_counts,0,sizeof phase_counts);
        run_trace(trace,n,true,false,&unused);
        printf("\"counts\":[");
        for(int i=0;i<PHASES;i++) printf("%s%" PRIu64,i?",":"",phase_counts[i]);
        printf("],");
        for(int i=0;i<r;i++){apply_batch(&reset[i],false);check_cells(reset[i].expected);}
        check_cells(initial);
        printf("\"verifiedBatches\":%d,\"verifiedResetBatches\":%d",n,r);
    } else {
        for(int i=0;i<3;i++){run_trace(trace,n,false,false,&unused);for(int j=0;j<r;j++)apply_batch(&reset[j],false);}
        if(us) start_timer(us);
        printf("\"samples\":[");
        for(int i=0;i<samples;i++) {
            uint64_t total=0;
            memset((void*)hits,0,sizeof hits); total_hits=0;
            for(int j=0;j<reps;j++) {
                run_trace(trace,n,false,true,&total);
                check_cells(trace[n-1].expected);
                for(int k=0;k<r;k++)apply_batch(&reset[k],false);
                check_cells(initial);
            }
            printf("%s{\"coreNs\":%" PRIu64 ",\"hits\":[",i?",":"",total);
            for(int k=0;k<PHASES;k++)printf("%s%d",k?",":"",(int)hits[k]);
            printf("],\"totalHits\":%d}",(int)total_hits);
        }
        if(us) CHECK(timer_delete(timer)==0);
        printf("]");
    }
    dispose_checked();
    printf(",\"disposed\":true}\n");
    free_batches(trace,n);free_batches(reset,r);free(initial);
}
