(defpackage #:supervisor-protocol/tests
  (:use #:cl #:rove #:rove-fixtures #:supervisor-protocol)
  (:local-nicknames (#:pp #:process-protocol)
                    (#:stack-path #:cl-stack-pathlib)
                    (#:sc #:compute-protocol)
                    (#:ss #:supervisor-protocol/search)))
