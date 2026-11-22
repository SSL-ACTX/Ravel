#define CAML_NAME_SPACE
#include <caml/mlvalues.h>
#include <caml/memory.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/threads.h>

#include <errno.h>
#include <fcntl.h>
#include <string.h>
#include <unistd.h>
#include "blake3.h"

CAMLprim value ravel_blake3_bytes(value v_data) {
    CAMLparam1(v_data);
    CAMLlocal1(v_out);

    mlsize_t len = caml_string_length(v_data);
    blake3_hasher hasher;
    blake3_hasher_init(&hasher);
    blake3_hasher_update(&hasher, Bytes_val(v_data), (size_t)len);

    v_out = caml_alloc_string(BLAKE3_OUT_LEN);
    blake3_hasher_finalize(&hasher, (uint8_t *)Bytes_val(v_out), BLAKE3_OUT_LEN);
    CAMLreturn(v_out);
}

CAMLprim value ravel_blake3_file(value v_path) {
    CAMLparam1(v_path);
    CAMLlocal1(v_out);

    char *path = strdup(String_val(v_path));
    if (!path) caml_failwith("ravel_blake3_file: out of memory");

    uint8_t out[BLAKE3_OUT_LEN];
    int saved_errno = 0;
    int failed = 0;

    caml_release_runtime_system();

    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0) {
        saved_errno = errno;
        failed = 1;
    } else {
        blake3_hasher hasher;
        blake3_hasher_init(&hasher);
        uint8_t buf[65536];
        for (;;) {
            ssize_t n = read(fd, buf, sizeof(buf));
            if (n > 0) {
                blake3_hasher_update(&hasher, buf, (size_t)n);
            } else if (n == 0) {
                break;
            } else if (errno == EINTR) {
                continue;
            } else {
                saved_errno = errno;
                failed = 1;
                break;
            }
        }
        close(fd);
        if (!failed) {
            blake3_hasher_finalize(&hasher, out, BLAKE3_OUT_LEN);
        }
    }

    free(path);
    caml_acquire_runtime_system();

    if (failed) {
        char msg[256];
        snprintf(msg, sizeof(msg), "ravel_blake3_file: %s", strerror(saved_errno));
        caml_failwith(msg);
    }

    v_out = caml_alloc_string(BLAKE3_OUT_LEN);
    memcpy(Bytes_val(v_out), out, BLAKE3_OUT_LEN);
    CAMLreturn(v_out);
}
