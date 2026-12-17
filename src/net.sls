(library (net)
  (export socket? socket-listen! socket-accept socket-descriptor socket-close!
          socket-shutdown! socket-shutdown-input! socket-shutdown-output!
          socket-input-port socket-output-port socket-send socket-receive
          socket-wait-input socket-wait-output
          make-socket-cancellation socket-cancellation? socket-cancel!
          socket-send-buffer-size socket-send-buffer-size-set!
          socket-receive-buffer-size socket-receive-buffer-size-set!

          &socket-error socket-error? socket-error-errno)
  (import (net private)))
