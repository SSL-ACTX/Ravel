#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>

#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <spawn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <termios.h>
#include <sys/resource.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#ifdef __linux__
#include <linux/fs.h>
#endif

extern char **environ;

static char **alloc_c_str_array(value v_arr) {
    mlsize_t n = Wosize_val(v_arr);
    char **out = calloc(n + 1, sizeof(char *));
    if (!out) return NULL;
    for (mlsize_t i = 0; i < n; i++) {
        out[i] = strdup(String_val(Field(v_arr, i)));
        if (!out[i]) {
            for (mlsize_t j = 0; j < i; j++) free(out[j]);
            free(out);
            return NULL;
        }
    }
    out[n] = NULL;
    return out;
}

static void free_c_str_array(char **arr) {
    if (!arr) return;
    for (size_t i = 0; arr[i] != NULL; i++) free(arr[i]);
    free(arr);
}

static pid_t spawn_with_cwd(const char *prog, char **c_argv, char **c_envp,
                            const char *cwd, int stdin_fd, int stdout_fd, int stderr_fd,
                            int *out_errno) {
    pid_t pid = fork();
    if (pid < 0) {
        *out_errno = errno;
        return -1;
    }
    if (pid == 0) {
        setpgid(0, 0);

        if (stdin_fd >= 0) {
            if (stdin_fd != STDIN_FILENO) {
                if (dup2(stdin_fd, STDIN_FILENO) < 0) _exit(127);
                close(stdin_fd);
            }
        } else {
            int devnull = open("/dev/null", O_RDONLY);
            if (devnull >= 0) {
                if (devnull != STDIN_FILENO) {
                    dup2(devnull, STDIN_FILENO);
                    close(devnull);
                }
            }
        }

        if (stdout_fd != STDOUT_FILENO) {
            if (dup2(stdout_fd, STDOUT_FILENO) < 0) _exit(127);
        }
        if (stderr_fd != STDERR_FILENO) {
            if (dup2(stderr_fd, STDERR_FILENO) < 0) _exit(127);
        }
        if (stdout_fd > STDERR_FILENO) close(stdout_fd);
        if (stderr_fd > STDERR_FILENO && stderr_fd != stdout_fd) close(stderr_fd);

        if (chdir(cwd) != 0) _exit(127);

        environ = c_envp;
        execvp(prog, c_argv);
        _exit(127);
    }

    setpgid(pid, pid);
    return pid;
}

/* 5 args total (no bytecode wrapper needed):
   (prog, argv, envp, cwd_opt, (stdin_fd, stdout_fd, stderr_fd)) */
CAMLprim value ravel_spawn(value v_prog, value v_argv, value v_envp,
                           value v_cwd_opt, value v_fds) {
    CAMLparam5(v_prog, v_argv, v_envp, v_cwd_opt, v_fds);

    const char *prog = String_val(v_prog);
    int stdin_fd  = Int_val(Field(v_fds, 0));
    int stdout_fd = Int_val(Field(v_fds, 1));
    int stderr_fd = Int_val(Field(v_fds, 2));

    char **c_argv = alloc_c_str_array(v_argv);
    char **c_envp = alloc_c_str_array(v_envp);
    if (!c_argv || !c_envp) {
        free_c_str_array(c_argv);
        free_c_str_array(c_envp);
        caml_failwith("ravel_spawn: out of memory");
    }

    pid_t pid = -1;
    int rc = 0;

    if (Is_block(v_cwd_opt)) {
        const char *cwd = String_val(Field(v_cwd_opt, 0));
        pid = spawn_with_cwd(prog, c_argv, c_envp, cwd, stdin_fd, stdout_fd, stderr_fd, &rc);
    } else {
        posix_spawnattr_t attr;
        posix_spawn_file_actions_t fa;
        posix_spawnattr_init(&attr);
        posix_spawn_file_actions_init(&fa);

        rc = posix_spawnattr_setflags(&attr, POSIX_SPAWN_SETPGROUP);
        if (rc == 0) rc = posix_spawnattr_setpgroup(&attr, 0);

        if (rc == 0) {
            if (stdin_fd >= 0) {
                if (stdin_fd != STDIN_FILENO) {
                    posix_spawn_file_actions_adddup2(&fa, stdin_fd, STDIN_FILENO);
                    posix_spawn_file_actions_addclose(&fa, stdin_fd);
                }
            } else {
                posix_spawn_file_actions_addopen(&fa, STDIN_FILENO, "/dev/null", O_RDONLY, 0);
            }

            if (stdout_fd != STDOUT_FILENO)
                posix_spawn_file_actions_adddup2(&fa, stdout_fd, STDOUT_FILENO);
            if (stderr_fd != STDERR_FILENO)
                posix_spawn_file_actions_adddup2(&fa, stderr_fd, STDERR_FILENO);

            if (stdout_fd > STDERR_FILENO)
                posix_spawn_file_actions_addclose(&fa, stdout_fd);
            if (stderr_fd > STDERR_FILENO && stderr_fd != stdout_fd)
                posix_spawn_file_actions_addclose(&fa, stderr_fd);

            rc = posix_spawnp(&pid, prog, &fa, &attr, c_argv, c_envp);
        }

        posix_spawn_file_actions_destroy(&fa);
        posix_spawnattr_destroy(&attr);
    }

    free_c_str_array(c_argv);
    free_c_str_array(c_envp);

    if (rc != 0 || pid < 0) {
        char msg[256];
        snprintf(msg, sizeof(msg), "ravel_spawn(%s): %s", prog, strerror(rc));
        caml_failwith(msg);
    }

    CAMLreturn(Val_int(pid));
}

/* Returns:
   | Still_running                         (Val_int 0)
   | Exited of int * int * int * int       (tag 0: code, peak_rss_kb, user_ms, sys_ms)
   | Signaled of int * int                 (tag 1: signal, peak_rss_kb) */
CAMLprim value ravel_wait4_nonblock(value v_pid) {
    CAMLparam1(v_pid);
    CAMLlocal1(res);

    pid_t pid = (pid_t)Int_val(v_pid);
    int status = 0;
    struct rusage ru;
    memset(&ru, 0, sizeof(ru));

    pid_t w;
    do {
        w = wait4(pid, &status, WNOHANG, &ru);
    } while (w < 0 && errno == EINTR);

    if (w == 0) {
        CAMLreturn(Val_int(0));
    }
    if (w < 0) {
        char msg[128];
        snprintf(msg, sizeof(msg), "ravel_wait4_nonblock(%d): %s", (int)pid, strerror(errno));
        caml_failwith(msg);
    }

    long rss_kb = ru.ru_maxrss;
    long user_ms = (ru.ru_utime.tv_sec * 1000L) + (ru.ru_utime.tv_usec / 1000L);
    long sys_ms  = (ru.ru_stime.tv_sec * 1000L) + (ru.ru_stime.tv_usec / 1000L);

    if (WIFEXITED(status)) {
        res = caml_alloc(4, 0);
        Store_field(res, 0, Val_int(WEXITSTATUS(status)));
        Store_field(res, 1, Val_long(rss_kb));
        Store_field(res, 2, Val_long(user_ms));
        Store_field(res, 3, Val_long(sys_ms));
        CAMLreturn(res);
    } else if (WIFSIGNALED(status)) {
        res = caml_alloc(2, 1);
        Store_field(res, 0, Val_int(WTERMSIG(status)));
        Store_field(res, 1, Val_long(rss_kb));
        CAMLreturn(res);
    }

    CAMLreturn(Val_int(0));
}

CAMLprim value ravel_kill_pgid(value v_pid, value v_sig) {
    CAMLparam2(v_pid, v_sig);
    pid_t pid = (pid_t)Int_val(v_pid);
    int sig = Int_val(v_sig);
    if (pid > 0) {
        if (kill(-pid, sig) < 0 && errno != ESRCH) {
            char msg[128];
            snprintf(msg, sizeof(msg), "ravel_kill_pgid(%d): %s", (int)pid, strerror(errno));
            caml_failwith(msg);
        }
    }
    CAMLreturn(Val_unit);
}

CAMLprim value ravel_pid_alive(value v_pid) {
    CAMLparam1(v_pid);
    pid_t pid = (pid_t)Int_val(v_pid);
    if (pid <= 0) CAMLreturn(Val_false);
    int rc = kill(pid, 0);
    if (rc == 0) CAMLreturn(Val_true);
    CAMLreturn(errno == ESRCH ? Val_false : Val_true);
}

CAMLprim value ravel_ficlone(value v_src_fd, value v_dst_fd) {
    CAMLparam2(v_src_fd, v_dst_fd);
#ifdef FICLONE
    int rc = ioctl(Int_val(v_dst_fd), FICLONE, Int_val(v_src_fd));
    CAMLreturn(rc == 0 ? Val_true : Val_false);
#else
    (void)v_src_fd; (void)v_dst_fd;
    CAMLreturn(Val_false);
#endif
}

CAMLprim value ravel_term_width(value v_unit) {
    CAMLparam1(v_unit);
    (void)v_unit;
    struct winsize ws;
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &ws) == 0 && ws.ws_col > 0) {
        CAMLreturn(Val_int((int)ws.ws_col));
    }
    const char *cols = getenv("COLUMNS");
    if (cols && atoi(cols) > 0) {
        CAMLreturn(Val_int(atoi(cols)));
    }
    CAMLreturn(Val_int(72));
}
