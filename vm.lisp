;;; Machine Virtuelle pour executer du code ASM compile depuis Lisp
;;; Instructions supportees : LOAD, ADD, SUB, MUL, DIV, LT, GT, EQ, CALL, RET, JMP, JZ, JNZ

(defpackage :vm
  (:use :cl)
  (:export :vm :run :make-vm :vm-stack :vm-functions :vm-call-stack 
           :vm-frame-args :vm-frame-locals :vm-pc :vm-current-code
           :register-function))

(in-package :vm)

;;; ----------------------------------------------------------------------------
;;; Structure de la VM
;;; ----------------------------------------------------------------------------

(defstruct vm
  (stack nil :type list)                ; Pile des valeurs
  (call-stack nil :type list)           ; Pile d'appels (retours)
  (functions (make-hash-table) :type hash-table)
  (pc 0 :type integer)                  ; Compteur d'instruction
  (current-code nil :type list)         ; Code actuellement execute
  (frame-args #() :type vector)         ; Arguments du frame courant
  (frame-locals (make-array 0 :initial-element 0))) ; Variables locales du frame

(defun normalize-op (op)
  (cond
    ((keywordp op) op)
    ((symbolp op)
     (intern (string-upcase (symbol-name op)) :keyword))
    ((stringp op)
     (intern (string-upcase op) :keyword))
    (t op)))

;;; ----------------------------------------------------------------------------
;;; Resolution des labels
;;; ----------------------------------------------------------------------------

(defun resolve-labels (code)
  "Remplace les labels par les indices correspondants."
  (let ((label-map (make-hash-table))
        (resolved '())
        (index 0))
    ;; Premiere passe : memoriser l'emplacement des labels
    (dolist (instr code)
      (if (eq (normalize-op (car instr)) :LABEL)
          (setf (gethash (cadr instr) label-map) index)
          (incf index)))
    ;; Deuxieme passe : remplacer les labels par leurs indices
    (dolist (instr code (nreverse resolved))
      (unless (eq (normalize-op (car instr)) :LABEL)
        (let ((op (normalize-op (car instr)))
              (args (cdr instr)))
          (cond
            ((member op '(:JMP :JZ :JNZ))
             (let ((target (car args)))
               (unless (gethash target label-map)
                 (error "Label inconnu: ~A" target))
               (push (list op (gethash target label-map)) resolved)))
            (t
              (push instr resolved))))))))

;;; ----------------------------------------------------------------------------
;;; Execution des instructions
;;; ----------------------------------------------------------------------------

(defun binary-op (vm fn)
  (let ((b (pop (vm-stack vm)))
        (a (pop (vm-stack vm))))
    (push (funcall fn a b) (vm-stack vm))))

(defun ensure-local-capacity (vm index)
  (let* ((locals (vm-frame-locals vm))
         (len (length locals)))
    (when (>= index len)
      (let ((new (make-array (1+ index) :initial-element 0)))
        (loop for i below len
              do (setf (aref new i) (aref locals i)))
        (setf locals new
              (vm-frame-locals vm) new)))
    (vm-frame-locals vm)))

(defun execute-instruction (vm instr)
  (let ((op (normalize-op (car instr)))
        (args (cdr instr)))
    (case op
      (:LOAD
       (push (car args) (vm-stack vm))
       t)

      (:POP
       (if (null (vm-stack vm))
           (error "POP sur pile vide")
           (pop (vm-stack vm)))
       t)

      (:ARG
       (let ((index (car args))
             (frame (vm-frame-args vm)))
         (if (or (null frame) (>= index (length frame)))
             (error "ARG: index ~A invalide (frame de taille ~A)" index (if frame (length frame) 0))
             (push (aref frame index) (vm-stack vm))))
       t)

      (:LOCAL-GET
       (let ((index (car args))
             (locals (vm-frame-locals vm)))
         (if (>= index (length locals))
             (error "LOCAL-GET: index ~A invalide" index)
             (push (aref locals index) (vm-stack vm))))
       t)

      (:LOCAL-SET
       (let ((index (car args))
             (value (pop (vm-stack vm))))
         (let ((locals (ensure-local-capacity vm index)))
           (setf (aref locals index) value)
           (push value (vm-stack vm))))
       t)

      (:ADD
       (binary-op vm #'+)
       t)

      (:SUB
       (binary-op vm #'-)
       t)

      (:MUL
       (binary-op vm #'*)
       t)

      (:DIV
        (binary-op vm (lambda (a b) (floor a b)))
        t)

      (:LT
       (binary-op vm (lambda (a b) (if (< a b) 1 0)))
       t)

      (:GT
       (binary-op vm (lambda (a b) (if (> a b) 1 0)))
       t)

      (:EQ
       ;; Utiliser EQL pour gerer a la fois nombres et symboles
       (binary-op vm (lambda (a b) (if (eql a b) 1 0)))
       t)

      (:LE
       (binary-op vm (lambda (a b) (if (<= a b) 1 0)))
       t)

      (:GE
       (binary-op vm (lambda (a b) (if (>= a b) 1 0)))
       t)

      (:NE
       (binary-op vm (lambda (a b) (if (not (eql a b)) 1 0)))
       t)

      (:CALL
       (let* ((name (car args))
              (arg-count (cadr args))
              (func-code (gethash name (vm-functions vm))))
         (unless func-code
           (error "Fonction inconnue: ~A" name))
         ;; Recuperer les arguments depuis la pile courante
         (let ((args-list (loop repeat arg-count collect (pop (vm-stack vm)))))
           (push (list :return-pc (1+ (vm-pc vm))
                       :code (vm-current-code vm)
                       :frame-args (vm-frame-args vm)
                       :frame-locals (vm-frame-locals vm))
                 (vm-call-stack vm))
           (setf (vm-frame-args vm)
                 (coerce (reverse args-list) 'vector)
                 (vm-frame-locals vm) (make-array 0 :initial-element 0))
           ;; Changer de code
           (setf (vm-current-code vm) func-code
                 (vm-pc vm) 0)
           nil))) ; PC deja positionne

      (:RET
       (let ((value (pop (vm-stack vm))))
         (if (null (vm-call-stack vm))
             (progn
               (setf (vm-frame-args vm) #()
                     (vm-frame-locals vm) (make-array 0 :initial-element 0))
               :return)
             (let ((frame (pop (vm-call-stack vm))))
               (setf (vm-current-code vm) (getf frame :code)
                     (vm-pc vm) (getf frame :return-pc)
                     (vm-frame-args vm) (getf frame :frame-args)
                     (vm-frame-locals vm) (getf frame :frame-locals))
               (push value (vm-stack vm))
               nil))))

      (:JMP
       (setf (vm-pc vm) (car args))
       nil)

      (:JZ
       (let ((value (pop (vm-stack vm))))
         (if (zerop value)
             (setf (vm-pc vm) (car args))
             (incf (vm-pc vm)))
         nil))

      (:JNZ
       (let ((value (pop (vm-stack vm))))
         (if (not (zerop value))
             (setf (vm-pc vm) (car args))
             (incf (vm-pc vm)))
         nil))

      ;; Manipulation de listes - BOOTSTRAPPING
      (:CONS
       (let ((cdr-val (pop (vm-stack vm)))
             (car-val (pop (vm-stack vm))))
         (push (cons car-val cdr-val) (vm-stack vm)))
       t)

      (:CAR
       (let ((lst (pop (vm-stack vm))))
         (push (car lst) (vm-stack vm)))
       t)

      (:CDR
       (let ((lst (pop (vm-stack vm))))
         (push (cdr lst) (vm-stack vm)))
       t)

      (:ATOM
       (let ((val (pop (vm-stack vm))))
         (push (if (atom val) 1 0) (vm-stack vm)))
       t)

      (:CONSP
       (let ((val (pop (vm-stack vm))))
         (push (if (consp val) 1 0) (vm-stack vm)))
       t)

      (:NULL
       (let ((val (pop (vm-stack vm))))
         (push (if (null val) 1 0) (vm-stack vm)))
       t)

      (:SYMBOLP
       (let ((val (pop (vm-stack vm))))
         (push (if (symbolp val) 1 0) (vm-stack vm)))
       t)

      (:NUMBERP
       (let ((val (pop (vm-stack vm))))
         (push (if (numberp val) 1 0) (vm-stack vm)))
       t)

      (t
       (error "Instruction inconnue: ~A" op)))))

;;; ----------------------------------------------------------------------------
;;; Boucle d'execution
;;; ----------------------------------------------------------------------------

(defun execute-code-internal (vm)
  (loop
    (let ((code (vm-current-code vm)))
      (when (>= (vm-pc vm) (length code))
        (return (first (vm-stack vm))))
      (let* ((instr (nth (vm-pc vm) code))
             (result (execute-instruction vm instr)))
        (when (eq result :return)
          (return (first (vm-stack vm))))
        (when result
          (incf (vm-pc vm)))))))

;;; ----------------------------------------------------------------------------
;;; API publique
;;; ----------------------------------------------------------------------------

(defun run (vm code)
  "Execute du code ASM dans la VM."
  (setf (vm-stack vm) nil
        (vm-call-stack vm) nil
        (vm-current-code vm) (resolve-labels code)
        (vm-pc vm) 0
        (vm-frame-args vm) #()
        (vm-frame-locals vm) (make-array 0 :initial-element 0))
  (execute-code-internal vm))

(defun register-function (vm name code)
  "Enregistre une fonction compilee dans la VM."
  (setf (gethash name (vm-functions vm))
        (resolve-labels code)))

