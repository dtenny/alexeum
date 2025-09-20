(in-package :cl-user)

(defpackage :alexeum-asd
  (:use :cl :asdf))

(in-package :alexeum-asd)

(defsystem :alexeum
  :version "0.1.0"
  :license "see LICENSE.txt"
  :description "A tiny subset of Alexandria and Serapeum package functionality."
  :components ((:file "package")
               (:file "alexandria")
               (:file "serapeum")
               (:file "serapeum-queue")))
