(defpackage #:supervisor-protocol/tests
  (:use #:cl #:rove #:rove-fixtures #:supervisor-protocol)
  (:local-nicknames (#:pp #:process-protocol)
                    (#:sc #:compute-protocol)
                    (#:ss #:supervisor-protocol/search)))
