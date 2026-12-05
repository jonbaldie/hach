#ifdef __APPLE__
#include <errno.h>
#include <sys/acl.h>

/* Darwin reports ENOENT when a descriptor has no extended ACL. Reject any
 * ACL rather than trying to reproduce the OS's effective-permission rules. */
int hach_no_extended_acl(int fd) {
    acl_t acl = acl_get_fd_np(fd, ACL_TYPE_EXTENDED);
    if (!acl) return errno == ENOENT;
    acl_free(acl);
    return 0;
}
#endif
