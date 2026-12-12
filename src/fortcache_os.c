/* Narrow OS layer for fortcache: path resolution, file status, process
 * replacement and a child run with captured output. */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <ftw.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

static char **unpack(const char *packed, int n) {
    char **argv = calloc((size_t)n + 1, sizeof(char *));
    if (!argv) return NULL;
    const char *p = packed;
    for (int i = 0; i < n; ++i) {
        argv[i] = (char *)p;
        p += strlen(p) + 1;
    }
    argv[n] = NULL;
    return argv;
}

int fc_realpath(const char *path, char *out, int cap) {
    char buf[PATH_MAX];
    if (!realpath(path, buf)) return errno ? errno : -1;
    if ((int)strlen(buf) >= cap) return ENAMETOOLONG;
    strcpy(out, buf);
    return 0;
}

int fc_stat(const char *path, long long *size, long long *mtime_ns, int *is_file) {
    struct stat st;
    if (stat(path, &st) != 0) return errno ? errno : -1;
    *size = (long long)st.st_size;
#ifdef __APPLE__
    *mtime_ns = (long long)st.st_mtimespec.tv_sec * 1000000000LL + st.st_mtimespec.tv_nsec;
#else
    *mtime_ns = (long long)st.st_mtim.tv_sec * 1000000000LL + st.st_mtim.tv_nsec;
#endif
    *is_file = S_ISREG(st.st_mode) ? 1 : 0;
    return 0;
}

int fc_executable(const char *path) {
    struct stat st;
    return stat(path, &st) == 0 && S_ISREG(st.st_mode) && access(path, X_OK) == 0;
}

int fc_getcwd(char *out, int cap) {
    return getcwd(out, (size_t)cap) ? 0 : (errno ? errno : -1);
}

/* Replace this process by the compiler; returns only on failure. */
int fc_exec(const char *path, const char *packed, int n) {
    char **argv = unpack(packed, n);
    if (!argv) return ENOMEM;
    execv(path, argv);
    int e = errno;
    free(argv);
    return e;
}

/* Run path with argv, standard output and error redirected to files;
 * returns the exit status, or -1 when the child did not exit normally. */
int fc_run(const char *path, const char *packed, int n, const char *out_path,
           const char *err_path) {
    char **argv = unpack(packed, n);
    if (!argv) return -1;
    pid_t pid = fork();
    if (pid < 0) { free(argv); return -1; }
    if (pid == 0) {
        int o = open(out_path, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0600);
        int e = open(err_path, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0600);
        if (o < 0 || e < 0 || dup2(o, 1) < 0 || dup2(e, 2) < 0) _exit(127);
        execv(path, argv);
        _exit(127);
    }
    free(argv);
    int status;
    while (waitpid(pid, &status, 0) < 0)
        if (errno != EINTR) return -1;
    return WIFEXITED(status) ? WEXITSTATUS(status) : -1;
}

/* Copy a file's bytes to a descriptor (1 or 2) to replay compiler output. */
int fc_cat(const char *path, int fd) {
    int in = open(path, O_RDONLY | O_CLOEXEC);
    if (in < 0) return errno;
    char buf[65536];
    ssize_t r;
    while ((r = read(in, buf, sizeof buf)) > 0) {
        ssize_t off = 0;
        while (off < r) {
            ssize_t w = write(fd, buf + off, (size_t)(r - off));
            if (w < 0) { if (errno == EINTR) continue; close(in); return errno; }
            off += w;
        }
    }
    close(in);
    return r < 0 ? errno : 0;
}

/* Append one short record atomically (O_APPEND) for the statistics file. */
int fc_append(const char *path, const char *text) {
    int fd = open(path, O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, 0644);
    if (fd < 0) return errno;
    ssize_t w = write(fd, text, strlen(text));
    close(fd);
    return w < 0 ? errno : 0;
}

int fc_mkdir_p(const char *path) {
    char buf[PATH_MAX];
    size_t n = strlen(path);
    if (n == 0 || n >= sizeof buf) return ENAMETOOLONG;
    strcpy(buf, path);
    for (char *p = buf + 1; *p; ++p) {
        if (*p != '/') continue;
        *p = '\0';
        if (mkdir(buf, 0755) != 0 && errno != EEXIST) return errno;
        *p = '/';
    }
    if (mkdir(buf, 0755) != 0 && errno != EEXIST) return errno;
    return 0;
}

static int rm_entry(const char *p, const struct stat *s, int f, struct FTW *w) {
    (void)s; (void)f; (void)w;
    return remove(p) == 0 || errno == ENOENT ? 0 : -1;
}

int fc_rmtree(const char *path) {
    struct stat st;
    if (lstat(path, &st) != 0) return errno == ENOENT ? 0 : errno;
    return nftw(path, rm_entry, 32, FTW_DEPTH | FTW_PHYS) == 0 ? 0 : -1;
}

int fc_unlink(const char *path) {
    return unlink(path) == 0 || errno == ENOENT ? 0 : errno;
}

int fc_pid(void) { return (int)getpid(); }

/* Point link at target, replacing an existing link. */
int fc_symlink(const char *target, const char *link) {
    if (unlink(link) != 0 && errno != ENOENT) return errno;
    return symlink(target, link) == 0 ? 0 : errno;
}
