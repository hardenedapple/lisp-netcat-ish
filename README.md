#Modular implementation of text-based network protocol interfaces

**Warning: highly experimental, and just for play.**

This repo is for based around the idea of creating the most minimal useful
interface to text-based network protocols.
Currently 2 protocols are implemented, IRC and FTP, though the FTP interface
does not yet handle binary files.

We split instructions into three sections, **connection.lisp** contains the
core of the implementation, consisting of those functions generic to all
multiplexing types, and all protocols.
Choice of network protocol can be made by loading one of the
**ftp_version{1,2}.lisp** files, **irc_code.lisp**, or some code written by the
user, while the multiplexing method can be chosen similarly, by loading
**select_code.lisp**, **concurrent_code.lisp**, or **event_handler.lisp**.
NOTE: there is no real benefit between the different multiplexing methods, I've
only kept multiple ones because I thought it would be fun.

The default IRC client only differs from a connection with netcat by
automatically handling PING requests from the server, while the default FTP
client is more interesting, handling the FTP data channel with the commands
`data-to-stdout`, `data-to-file` and `data-from-file` .
Their functionality can easily be extended at runtime with the `ADD-FUNCTION`
macro which is best understood by veiwing the code in **connection.lisp**.

The choice of multiplexing method is between a single thread using select on
`*STANDARD-INPUT*` and the socket connecting to the server, and one thread
listening on each of the connections.
This shouldn't have an effect on the operation if you follow the extension guide
below.

This work is designed to be used directly from a command line Common Lisp
interpreter, but if more control is required, you can uncomment the code
starting a `SWANK` server and connect to the running client through `SLIME`.
The helper function `ADD-IRC-FUNCTION` is provided to more easily add functions
into the running client.

This does not work when attempting to run from within the SLIME-REPL, as
`*STANDARD-INPUT*` in slime doesnt have a concept of data being ready.

To manage encrypted connections, we use the
[cl+ssl](https://common-lisp.net/project/cl-plus-ssl/) library.

Outside of the modular method, the file **implementation_independant.lisp**
doesn't directly use any SBCL modules, in an attempt to allow this project to
run on other implementations.
This currently hasn't been tested, and is unlikely to be done so in the near
future.
Instead of `SB-THREAD` it uses
[bordeaux-threads](https://common-lisp.net/project/bordeaux-threads/) to split
talking to the user and talking to the server, and it uses the
[usocket](https://common-lisp.net/project/usocket/) library rather than
`SB-BSD-SOCKETS` for network connections.

##Use
The files **irc_client.lisp** and **ftp_client.lisp** show how to put together,
and run a client.

The basic idea is shown below
```lisp
;; Always have to load the connection "base"
(load "connection.lisp")

;; Decide whether to use select(2), threads or the sbcl event loop to manage the
;; connection
(load "select_code.lisp")
;; (load "concurrent_code.lisp")
;; (load "event_handler.lisp")

;; Decide whether you want an IRC client or an FTP client
(load "irc_code.lisp")
;; (load "ftp_version1.lisp")
;; (load "ftp_version2.lisp")

;; Start the connection
(let ((my-connection (make-instance *default-connection-name*)))
  (establish-connection my-connection)
  (main-loop my-connection))
```

The variable `*DEFAULT-CONNECTION-NAME*` is defined in the protocol module
respectively for convenience.

##Extension
The protocols and multiplexing methods are strongly decoupled from each other,
but they both rely on the classes and functions defined in **connection.lisp**.

###Add another protocol
Make a new class that inherits from the `CONNECTION` class and set
`*DEFAULT-CONNECTION-NAME*` to the name of this new class.

Implement the `DEFAULT-USER-FUNCTIONS` and `DEFAULT-SERVER-FUNCTIONS` methods
for this new class, these should return a list of predicate, action function
pairs to work with data coming from the user and from the server respectively.
Both functions should take the line read from whichever interface as their only
argument, and the predicate should return `T` or `NIL` depending on whether
this pair deals with this line.
The action function should take the line and run some action based on it,
returning some true value if there is more processing to be done, `NIL`
otherwise.

These functions are the only interface that the multiplexing methods have with
the protocols.
One to keep in mind however, is that any actions requiring some communication
with the server must delegate this to the multiplexing code.
The two multiplexing methods implemented at the moment behave differently in
that the select(2) method doesn't handle input from the server while an action
is being run, but the threading method does.
In order to work with both methods, any protocol that requires communication
with the server must implement this in the `DEFAULT-*-FUNCTIONS`, and return
from the action function to let this take affect.

###Add another multiplexing method
Write a `CONNECTION` class inheriting from `BASE-CONNECTION` and including any
extra slots needed.
Make sure the `WRITE-TO-CONNECTION` generic function is implemented properly
for this class, and that the default `DEFAULT-*-FUNCTIONS` generics work for
your class.

Write a function called `MAIN-LOOP` which takes a `CONNECTION` class, waits for
input from both `*STANDARD-INPUT*` and `(CONNECTION-STREAM CONNECTION)` and when
a line of input appears on these streams, calls `APPLY-APPROPRIATE-ACTIONS` with
the line of input, and either `(USER-FUNCTIONS CONNECTION)` or
`(SERVER-FUNCTIONS CONNECTION)` respectively.
