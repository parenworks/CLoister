;;;; config.lisp - Runtime configuration for CLoister

(in-package #:cloister)

(defclass cloister-config ()
  ((name :initarg :name :accessor config-name :initform "CLoister"
         :documentation "Server name used in source prefixes and numerics")
   (network :initarg :network :accessor config-network :initform "CLoisterNet"
            :documentation "Network name advertised in RPL_WELCOME")
   (host :initarg :host :accessor config-host :initform "127.0.0.1"
         :documentation "Listen address")
   (port :initarg :port :accessor config-port :initform 6667
         :documentation "Listen port")
   (motd :initarg :motd :accessor config-motd
         :initform '("CLoist - a Common Lisp IRC server."
                     "Completing the full-stack CL IRC ecosystem.")
         :documentation "Message of the day lines"))
  (:documentation "Runtime configuration for CLoister."))

(defvar *config* (make-instance 'cloister-config)
  "Active configuration instance.")

(defparameter *multiline-max-bytes* 8192
  "Largest draft/multiline message accepted, in bytes.")

(defparameter *multiline-max-lines* 24
  "Most lines accepted in one draft/multiline message.")
