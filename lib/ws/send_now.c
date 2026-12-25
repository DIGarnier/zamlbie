#include <sys/types.h>
#include <sys/socket.h>
#include <caml/mlvalues.h>

/* Where it is missing, as on macOS, Eio has the signal ignored. */
#ifndef MSG_NOSIGNAL
#define MSG_NOSIGNAL 0
#endif

/* Never waits. Returns how many bytes the system took, 0 if none for any reason: if the
   connection is broken, whoever waits for its input will notice. */
CAMLprim value zamlbie_send_now(value fd, value bytes, value off, value len)
{
  ssize_t sent = send(Int_val(fd), Bytes_val(bytes) + Long_val(off), Long_val(len),
                      MSG_DONTWAIT | MSG_NOSIGNAL);
  return Val_long(sent < 0 ? 0 : sent);
}
