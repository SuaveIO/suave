/// Listening sockets opened by a service manager and handed to Suave, as
/// systemd does with socket activation. The manager owns the ports, so they
/// stay open while the server restarts: connections that arrive meanwhile
/// wait in the listen queue and are answered once it is back, instead of
/// being refused.
///
/// Call `SocketActivation.listen ()` before starting the server. A binding
/// whose address and port match a socket handed over uses that socket (with
/// one acceptor) instead of opening its own; other bindings are unaffected.
/// `add` hands over a socket opened some other way.
module Suave.SocketActivation

open System
open System.Collections.Concurrent
open System.Net
open System.Net.Sockets
open System.Runtime.InteropServices

[<DllImport("libc", SetLastError = true)>]
extern int private fcntl(int fd, int cmd, int arg)

let private F_SETFD = 2
let private FD_CLOEXEC = 1

/// The first descriptor systemd passes (SD_LISTEN_FDS_START).
let private firstDescriptor = 3

let private keyOf (endpoint : IPEndPoint) = endpoint.ToString()

let private sockets = ConcurrentDictionary<string, Socket>()

/// Sockets handed over that bindings cannot use (not TCP over IP), kept so
/// that their descriptors are not closed behind the service manager's back.
let private others = ConcurrentBag<Socket>()

/// Hands over a listening TCP socket: the binding with its address and port
/// will use it instead of opening its own.
let add (socket : Socket) =
  match socket.LocalEndPoint with
  | :? IPEndPoint as endpoint -> sockets.[keyOf endpoint] <- socket
  | _ -> invalidArg (nameof socket) "the socket is not bound to an IP address and port"

/// The socket handed over for `endpoint`, if there is one. Each is used once.
let internal take (endpoint : IPEndPoint) =
  match sockets.TryRemove(keyOf endpoint) with
  | true, socket -> Some socket
  | _ -> None

/// Takes the listening sockets systemd passed to this process (LISTEN_PID
/// and LISTEN_FDS) and returns the addresses they are bound to: empty when it
/// passed none, or passed them to another process. The variables are then
/// removed and the descriptors marked close-on-exec, so that child processes
/// inherit neither.
let listen () : IPEndPoint list =
  let variable (name : string) = Environment.GetEnvironmentVariable name
  match Int32.TryParse(variable "LISTEN_PID"), Int32.TryParse(variable "LISTEN_FDS") with
  | (true, pid), (true, count) when pid = Environment.ProcessId && count > 0 && not (RuntimeInformation.IsOSPlatform OSPlatform.Windows) ->
    for name in [ "LISTEN_PID"; "LISTEN_FDS"; "LISTEN_FDNAMES" ] do
      Environment.SetEnvironmentVariable(name, null)
    [ for descriptor in firstDescriptor .. firstDescriptor + count - 1 do
        fcntl(descriptor, F_SETFD, FD_CLOEXEC) |> ignore
        let socket = new Socket(new SafeSocketHandle(nativeint descriptor, true))
        match socket.LocalEndPoint with
        | :? IPEndPoint as endpoint when socket.SocketType = SocketType.Stream ->
          add socket
          yield endpoint
        | _ -> others.Add socket ]
  | _ -> []