#include <dlfcn.h>
#include <pthread.h>
#include <stdio.h>

/* This executable definition preempts the DSO definition through the GOT. */
unsigned long lp64d_got_word = 0x1122334455667788UL;

struct tls_api {
    unsigned long (*read)(void);
    void (*write)(unsigned long);
};

enum { iterations = 256 };

struct atomic_worker {
    pthread_barrier_t *start;
    unsigned long (*add)(unsigned long *, unsigned long);
    unsigned long *counter;
    unsigned long old_values[iterations];
};

/* Start together and save each old value in thread-private storage. */
static void *increment(void *argument)
{
    struct atomic_worker *worker = argument;
    pthread_barrier_wait(worker->start);
    for (unsigned index = 0; index < iterations; ++index) {
        worker->old_values[index] = worker->add(worker->counter, 1);
    }
    return NULL;
}

/* Independent workers must observe each old counter value exactly once. */
static int check_atomic_add(unsigned long (*add)(unsigned long *, unsigned long))
{
    pthread_barrier_t start;
    unsigned long counter = 0;
    struct atomic_worker a = { &start, add, &counter, { 0 } };
    struct atomic_worker b = { &start, add, &counter, { 0 } };
    pthread_t thread;
    if (pthread_barrier_init(&start, NULL, 2) != 0 ||
        pthread_create(&thread, NULL, increment, &a) != 0) {
        return 1;
    }
    increment(&b);
    if (pthread_join(thread, NULL) != 0 || pthread_barrier_destroy(&start) != 0 ||
        counter != 2 * iterations) {
        return 2;
    }
    unsigned char seen[2 * iterations] = { 0 };
    for (unsigned index = 0; index < iterations; ++index) {
        unsigned long first = a.old_values[index];
        unsigned long second = b.old_values[index];
        if (first >= sizeof(seen) || second >= sizeof(seen) || seen[first]++ || seen[second]++) {
            return 3;
        }
    }
    return 0;
}

/* Verify that the library has a separate initial TLS value on a second thread. */
static void *check_thread(void *argument)
{
    const struct tls_api *tls = argument;
    if (tls->read() != 31) {
        return argument;
    }
    tls->write(72);
    return tls->read() == 72 ? NULL : argument;
}

/* Load native Open64 code and validate it from a GCC-built Linux process. */
int main(void)
{
    void *dso = dlopen("./liblp64d-open64.so", RTLD_NOW | RTLD_LOCAL);
    if (!dso) {
        fprintf(stderr, "%s\n", dlerror());
        return 1;
    }
    double (*forward)(unsigned long, double, unsigned long) = dlsym(dso, "lp64d_forward");
    unsigned long (*read_got)(void) = dlsym(dso, "lp64d_got");
    struct tls_api tls = { dlsym(dso, "lp64d_tls"), dlsym(dso, "lp64d_set_tls") };
    unsigned long (*add)(unsigned long *, unsigned long) = dlsym(dso, "lp64d_atomic_add");
    unsigned long (*xor)(unsigned long *, unsigned long) = dlsym(dso, "lp64d_atomic_xor");
    unsigned long (*fence)(void) = dlsym(dso, "lp64d_sync_fence");
    if (!forward || !read_got || !tls.read || !tls.write || !add || !xor || !fence) {
        return 2;
    }
    if (forward(lp64d_got_word, 2.5, 17) != 19.5 || read_got() != lp64d_got_word) {
        fprintf(stderr, "mixed call or GOT check failed (GOT=%lx)\n", read_got());
        return 3;
    }
    if (tls.read() != 31) {
        return 4;
    }
    tls.write(46);
    pthread_t worker;
    void *status;
    if (pthread_create(&worker, NULL, check_thread, &tls) != 0 ||
        pthread_join(worker, &status) != 0 || status || tls.read() != 46) {
        return 5;
    }
    unsigned long word = 0x8000000000000001UL;
    if (xor(&word, 0x8000000000000101UL) != 0x8000000000000001UL ||
        word != 0x100 || fence() != 73 || check_atomic_add(add) != 0) {
        fprintf(stderr, "LP64D atomic update or fence failed\n");
        return 6;
    }
    return dlclose(dso) != 0;
}
