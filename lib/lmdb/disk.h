/* What is asked of the disk, and of the system about it. The test of power failures brings a disk.c of its own, which
   keeps a record of all this and then leaves out whatever a disk may lose. */

#ifndef BURROW_DISK_H
#define BURROW_DISK_H

#include <stddef.h>
#include <stdint.h>
#include <sys/types.h>
#include <sys/uio.h>

/* An int that comes back is 0 or an errno. */

/* The data file, for whoever writes to it: one at a time. */
typedef struct burrow_disk burrow_disk;

burrow_disk *burrow_disk_open(int fd);
void burrow_disk_close(burrow_disk *);

/* Where in memory this part of the file is to be written, or NULL if it has to be written by the call that follows. */
void *burrow_disk_place(burrow_disk *, size_t size, off_t at);

/* [size] is that of all parts together. */
int burrow_disk_write(burrow_disk *, const struct iovec *parts, int n, size_t size, off_t at);

/* Writes a meta page. It ends with the number of its transaction, and that is 0 while the rest of it changes. */
int burrow_disk_publish(burrow_disk *, const void *meta, size_t size, off_t at);

/* writes to any other file */
int burrow_disk_put(int fd, const void *data, size_t size, off_t at);

/* A file that was not there. */
int burrow_disk_create(const char *path, int *file);

/* All that was written to the file before this comes to the disk before anything that is written after it. */
int burrow_disk_order(int fd);

/* That holds for this file, too, as soon as another one on this disk is put in order. For several files this costs less than to do that with each. */
int burrow_disk_send(int fd);

/* All that was written to the file is on the disk now, and there after a power failure. */
int burrow_disk_sync(int fd);

/* The same for the names of the files in a directory, but for macOS: there they are only sent, and on the disk when any file on it is synced after that. */
int burrow_disk_sync_names(const char *dir);

/* That in three steps, for whoever cannot go back any more when he comes to the second one: only the first one needs another open file. */
int burrow_disk_open_names(const char *dir, int *names);
int burrow_disk_send_names(int names);
void burrow_disk_close_names(int names);

/* Deletes a file. Until the names are synced it can be there again after a power failure. */
int burrow_disk_remove(const char *path);

/* The file is read where it is mapped, and who comes to a part that is not in memory waits for it. This one is needed soon: the disk is told, and
   nobody waits here. */
void burrow_disk_expect(int fd, off_t at, size_t size);

/* whether the page of the system that has this byte of it is in memory */
int burrow_disk_is_near(const void *map, off_t at);

/* in nanoseconds, from any beginning */
uint64_t burrow_disk_clock(void);

/* Names the file, its disk, and the time since the system was started and the disk was connected. As long as the name is the same, what was written to the
   file is there, be it on the disk or in the memory of the system. Empty if there is no telling. */
enum { BURROW_RUN = 80 };
int burrow_disk_run(int fd, char name[BURROW_RUN]);

#endif
