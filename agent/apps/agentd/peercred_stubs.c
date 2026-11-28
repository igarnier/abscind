/* The pid of a Unix socket's peer (SO_PEERCRED), for agentd's status
   answer (pt6w50dr): the clients connected to its socket, and their
   ancestors, are not the agent's work. Linux only, which agentd's
   container is. -1 when it cannot be read. */
#define _GNU_SOURCE
#include <sys/socket.h>
#include <caml/mlvalues.h>

value abscind_peer_pid(value fd)
{
  struct ucred cred;
  socklen_t len = sizeof cred;
  if (getsockopt(Int_val(fd), SOL_SOCKET, SO_PEERCRED, &cred, &len) == -1)
    return Val_int(-1);
  return Val_int(cred.pid);
}
