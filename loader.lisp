;;; Chargeur pour compiler et lancer des expressions dans la VM

(defpackage :loader
  (:use :cl)
  (:export :run-express :make-machine :test-run
           :*default-machine*))

(in-package :loader)

;;; Crée une nouvelle machine virtuelle par défaut
(defvar *default-machine* nil
  "La machine virtuelle par défaut pour l'exécution")

(defun make-machine (&optional (size 10000))
  "Create a VM and set *default-machine*"
  (declare (ignore size))
  (setf *default-machine* (vm:make-vm))
  (format t "~%========================================~%")
  (format t "  Machine virtuelle creee~%")
  (format t "========================================~%~%")
  *default-machine*)

(defun compile-defun-list (defs machine)
  "Compile and register defun list in MACHINE"
  (dolist (def defs)
    (when (and (consp def) (eq (car def) 'defun))
      (let* ((compiled (compiler:compile-defun def))
             (name (first compiled))
             (code (second compiled)))
        (vm:register-function machine name code)
        (format t "  -> Fonction '~A' enregistree~%" name)))))

(defun run-express (machine expr &optional (defs '()))
  "Compile defs (opt) then run EXPR on MACHINE"

  ;; Enregistrer les définitions de fonction
  (when defs
    (compile-defun-list defs machine))

  ;; Compiler l'expression
  (let* ((compiled-code (compiler:compile-expr expr))
          (result (vm:run machine compiled-code)))
     (format t "  -> Resultat: ~A~%" result)
     result))

(defun test-run (expr)
  "Compile et exécute une expression (création de machine temporaire).

  EXPR : Expression Lisp à exécuter"
  (unless *default-machine*
    (make-machine))
  (let ((code (compiler:compile-expr expr))
        (result (vm:run *default-machine* (compiler:compile-expr expr))))
    (format t "  Expression: ~A~%" expr)
    (format t "  -> Resultat: ~A~%" result)
    result))

(format t "~%========================================~%")
(format t "  LOADER PRET~%")
(format t "========================================~%")
