#define _GNU_SOURCE
#include <fcntl.h>

/* A directory descriptor used for fstat and relative opens needs only search
 * permission. listSessionFiles opens "." separately when a listing is needed. */
int hach_open_session_directory(int parent, const char *path) {
#ifdef O_SEARCH
    int access = O_SEARCH;
#else
    int access = O_PATH;
#endif
    return openat(parent < 0 ? AT_FDCWD : parent, path,
                  access | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
}
