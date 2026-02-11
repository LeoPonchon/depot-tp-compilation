;;; Compilateur Lisp pour la VM
;;; Transforme des expressions Lisp en instructions ASM

(defpackage :compiler
  (:use :cl)
  (:export :compile-expr :compile-defun :compile-program))

(in-package :compiler)

(defparameter +locals-count-key+ :__locals-count)

(defun make-base-env ()
  (let ((env (make-hash-table :test 'eq)))
    (setf (gethash +locals-count-key+ env) 0)
    env))

(defun clone-env (env)
  (let ((new (make-base-env)))
    (when env
      (maphash (lambda (k v)
                 (unless (eq k +locals-count-key+)
                   (setf (gethash k new) v)))
               env)
      (setf (gethash +locals-count-key+ new)
            (gethash +locals-count-key+ env 0)))
    new))

(defun env-add-local (env symbol)
  (let ((index (gethash +locals-count-key+ env 0)))
    (setf (gethash symbol env) (cons :local index))
    (setf (gethash +locals-count-key+ env) (1+ index))
    index))

(defun env-has-lexicals-p (env)
  "Renvoie T si l'environnement contient des variables locales/arguments (autres que le compteur interne)."
  (let ((has-lexicals nil))
    (when env
      (maphash (lambda (k v)
                 (declare (ignore v))
                 (unless (eq k +locals-count-key+)
                   (setf has-lexicals t)))
               env))
    has-lexicals))

(defun contains-symbol-p (sym expr)
  "Test recursivement si SYM apparait quelque part dans EXPR."
  (cond
    ((eq expr sym) t)
    ((consp expr)
     (or (contains-symbol-p sym (car expr))
         (contains-symbol-p sym (cdr expr))))
    (t nil)))

(defun eval-lambda-constant (expr)
  "Evalue EXPR cote Common Lisp pour les cas simples contenant des LAMBDA.
Si l'evaluation echoue (par exemple a cause de la syntaxe specifique de CLISP),
on renvoie EXPR tel quel pour qu'il soit traite comme une donnee constante."
  (handler-case
      (eval expr)
    (error (e)
      (declare (ignore e))
      expr)))

(defun compile-progn (forms env)
  (let ((count (length forms)))
    (cond
      ((zerop count) '((LOAD 0)))
      (t
       (let ((code '()))
         (loop for expr in forms
               for idx from 0
               do (setf code (append code (compile-expr expr env)))
                  (when (< idx (1- count))
                    (setf code (append code '((POP))))))
          code)))))

;;; ---------------------------------------------------------------------------
;;; Compilation d'expressions
;;; ---------------------------------------------------------------------------

(defun compile-expr (expr &optional var-map)
  "Compile une expression Lisp en instructions pour la VM.
VAR-MAP est une hash-table qui mappe les noms de variables a leur index (0 = premier arg)."
  (cond
    ((numberp expr)
     `((LOAD ,expr)))

    ((symbolp expr)
     (cond
       ;; Constantes booléennes
       ((eq expr 't)
        `((LOAD 1)))
       ((eq expr 'nil)
        `((LOAD 0)))
       ;; Variables
       (t
        (let* ((env (or var-map (make-base-env)))
               (entry (gethash expr env)))
          (cond
            ((null entry)
             (error "Variables non supportees (pas de contexte): ~A" expr))
            ((eq (car entry) :arg)
             `((ARG ,(cdr entry))))
            ((eq (car entry) :local)
             `((LOCAL-GET ,(cdr entry))))
            (t
             (error "Entree de variable invalide: ~A" entry)))))))

    ((listp expr)
     (let ((op (car expr))
           (args (cdr expr)))
       (cond
         ;; fermetures / lambdas (version simplifiee) :
         ;; si l'expression contient un LAMBDA mais aucun contexte lexical,
         ;; on l'evalue cote Common Lisp et on insere le resultat comme constante.
         ((and (contains-symbol-p 'lambda expr)
               (not (env-has-lexicals-p (or var-map (make-base-env)))))
          `((LOAD ,(eval-lambda-constant expr))))

         ;; Traitement special de SETF pour eviter les conflits avec le SETF natif de CL
         ((eq op 'setf)
          (if (and (= (length args) 2) (symbolp (first args)))
              (let* ((var (first args))
                     (value-expr (second args))
                     (env (or var-map (make-base-env)))
                     (entry (gethash var env)))
                (unless (and entry (eq (car entry) :local))
                  (error "SETF supporte seulement les variables locales: ~A" var))
                (append (compile-expr value-expr env)
                        `((LOCAL-SET ,(cdr entry)))))
              (error "Forme SETF non supportee: ~A" args)))

         ;; quote : constante litterale (symboles, listes, etc.)
         ((eq op 'quote)
          (cond
            ((= (length args) 1)
             `((LOAD ,(first args))))
            (t
             (error "Forme QUOTE non supportee: ~A" expr))))

         ;; progn : sequence d'expressions
         ((eq op 'progn)
          (compile-progn args var-map))

         ;; let lexical avec variables locales
         ((eq op 'let)
          (let* ((bindings (first args))
                 (body (rest args))
                 (parent-env (or var-map (make-base-env)))
                 (env (clone-env parent-env))
                 (code '()))
            (dolist (binding bindings)
              (multiple-value-bind (var init)
                  (if (and (consp binding) (rest binding))
                      (values (first binding) (second binding))
                      (values (if (consp binding) (first binding) binding) 0))
                (setf code (append code (compile-expr init parent-env)))
                (let ((index (env-add-local env var)))
                  (setf code (append code `((LOCAL-SET ,index)))))))
            (if body
                (append code (compile-progn body env))
                (append code '((LOAD 0))))))

          ;; boucle de type (loop while <cond> do <body>...)
          ((eq op 'loop)
           (let* ((len (length args))
                  (first-sym (when (and (>= len 1) (symbolp (first args)))
                               (string-upcase (symbol-name (first args)))))
                  (third-sym (when (and (>= len 3) (symbolp (third args)))
                               (string-upcase (symbol-name (third args))))))
             (if (and (>= len 4)
                      (string= first-sym "WHILE")
                      (string= third-sym "DO"))
                 (let* ((condition (second args))
                        (body (cdddr args))
                        (start-label (gensym "loop-start"))
                        (end-label (gensym "loop-end"))
                        (code `((LABEL ,start-label))))
                   (setf code (append code (compile-expr condition var-map)))
                   (setf code (append code `((JZ ,end-label))))
                   (when body
                     (setf code (append code (compile-progn body var-map)))
                     (setf code (append code '((POP)))))
                   (setf code (append code `((JMP ,start-label)
                                             (LABEL ,end-label)
                                             (LOAD 0)))))
                 (error "Forme LOOP non supportee: ~A" args))))

         ;; labels : fonctions locales (version simplifiee, sans capture lexicale)
         ((eq op 'labels)
          ;; Pour l'instant, on ne gere que les cas sans variables locales/arguments
          ;; captures : on evalue l'expression via l'interpreteur Lisp et on
          ;; insere le resultat comme constante.
          (let* ((env (or var-map (make-base-env))))
            (when (env-has-lexicals-p env)
              (error "labels avec variables locales/arguments non supporte pour le moment: ~A"
                     expr))
            `((LOAD ,(eval-lambda-constant expr)))))

         ;; cond : arborescence de conditions
         ((eq op 'cond)
          (let* ((clauses args)
                 (end-label (gensym "cond-end"))
                 (code '()))
            (dolist (clause clauses)
              (let ((test (first clause))
                    (body (rest clause))
                    (next-label (gensym "cond-next")))
                (setf code (append code (compile-expr test var-map)))
                (setf code (append code `((JZ ,next-label))))
                (if body
                    (setf code (append code (compile-progn body var-map)))
                    (setf code (append code '((LOAD 0)))))
                (setf code (append code `((JMP ,end-label)
                                          (LABEL ,next-label))))))
            (setf code (append code `((LOAD 0)
                                      (LABEL ,end-label))))
            code))

         ;; and : conjonction logique (court-circuit)
         ((eq op 'and)
          (if (null args)
              '((LOAD 1))
              (let ((code '())
                    (end-label (gensym "and-end")))
                (dolist (expr args)
                  (setf code (append code (compile-expr expr var-map)))
                  ;; Si faux (0), sauter à la fin
                  (setf code (append code `((JZ ,end-label)))))
                ;; Si tous les tests passent, charger 1 (vrai)
                (setf code (append code `((LOAD 1)
                                          (LABEL ,end-label))))
                code)))

         ;; or : disjonction logique (court-circuit)
         ((eq op 'or)
          (if (null args)
              '((LOAD 0))
              (let ((code '())
                    (end-label (gensym "or-end")))
                (dolist (expr args)
                  (setf code (append code (compile-expr expr var-map)))
                  ;; Si vrai (non-zéro), sauter à la fin
                  (setf code (append code `((JNZ ,end-label)))))
                ;; Si aucun test n'est vrai, charger 0 (faux)
                (setf code (append code `((LOAD 0)
                                          (LABEL ,end-label))))
                code)))

         ;; case : selection multi-branches
         ((eq op 'case)
          (let* ((key-expr (first args))
                 (clauses (rest args))
                 (parent-env (or var-map (make-base-env)))
                 (env (clone-env parent-env))
                 (code '())
                 (end-label (gensym "case-end"))
                 (key-index (env-add-local env (gensym "case-key")))
                 (compiled-clauses '())
                 (otherwise-body nil)
                 (otherwise-label nil))
            ;; Compiler la cle et la stocker dans une variable locale dediee
            (setf code (append code (compile-expr key-expr parent-env)))
            (setf code (append code `((LOCAL-SET ,key-index))))
            ;; Premiere passe : preparer les clauses
            (dolist (clause clauses)
              (let ((keys (first clause))
                    (body (rest clause)))
                (cond
                  ((eq keys 'otherwise)
                   (setf otherwise-body body
                         otherwise-label (gensym "case-otherwise")))
                  (t
                   (let ((label (gensym "case-clause")))
                     (push (list keys body label) compiled-clauses))))))
            (setf compiled-clauses (nreverse compiled-clauses))
            ;; Generation de la partie tests
            (dolist (cl compiled-clauses)
              (destructuring-bind (keys body label) cl
                (declare (ignore body))
                (let ((keys-list (if (and (consp keys) (not (null keys)))
                                     keys
                                     (list keys))))
                  (dolist (k keys-list)
                    (unless (or (symbolp k) (numberp k))
                      (error "Cle CASE non supportee: ~A" k))
                    (setf code
                          (append code
                                  `((LOCAL-GET ,key-index)
                                    (LOAD ,k)
                                    (EQ)
                                    (JNZ ,label))))))))
            ;; Si aucune clause ne matche, aller vers otherwise ou valeur par defaut
            (if otherwise-label
                (setf code (append code `((JMP ,otherwise-label))))
                (setf code (append code `((LOAD 0)
                                          (JMP ,end-label)))))
            ;; Generation des corps des clauses
            (dolist (cl compiled-clauses)
              (destructuring-bind (keys body label) cl
                (declare (ignore keys))
                (setf code (append code `((LABEL ,label))))
                (setf code (append code (if body
                                            (compile-progn body env)
                                            '((LOAD 0)))))
                (setf code (append code `((JMP ,end-label))))))
            ;; Clause otherwise
            (when otherwise-label
              (setf code (append code `((LABEL ,otherwise-label))))
              (setf code (append code (if otherwise-body
                                          (compile-progn otherwise-body env)
                                          '((LOAD 0)))))
              (setf code (append code `((JMP ,end-label)))))
            ;; Fin du CASE
            (setf code (append code `((LABEL ,end-label))))
            code))

         (t
          (case op
            ((+ - * /)
             (let ((code '()))
               (dolist (arg args)
                 (setf code (append code (compile-expr arg var-map))))
               (ecase op
                 (+ (append code '((ADD))))
                 (- (append code '((SUB))))
                 (* (append code '((MUL))))
                 (/ (append code '((DIV)))))))

            ((< > = <= >= /=)
             (let ((code '()))
               (dolist (arg args)
                 (setf code (append code (compile-expr arg var-map))))
               (ecase op
                 (< (append code '((LT))))
                 (> (append code '((GT))))
                 (= (append code '((EQ))))
                 (<= (append code '((LE))))
                 (>= (append code '((GE))))
                 (/= (append code '((NE)))))))

            ;; Opérateurs de liste pour bootstrapping
            ((cons)
             (append (compile-expr (first args) var-map)
                     (compile-expr (second args) var-map)
                     '((CONS))))

            ((car)
             (append (compile-expr (first args) var-map)
                     '((CAR))))

            ((cdr)
             (append (compile-expr (first args) var-map)
                     '((CDR))))

            ((atom)
             (append (compile-expr (first args) var-map)
                     '((ATOM))))

            ((consp)
             (append (compile-expr (first args) var-map)
                     '((CONSP))))

            ((null)
             (append (compile-expr (first args) var-map)
                     '((NULL))))

            ((symbolp)
             (append (compile-expr (first args) var-map)
                     '((SYMBOLP))))

            ((numberp)
             (append (compile-expr (first args) var-map)
                     '((NUMBERP))))

           ((if)
            (let* ((cond-code (compile-expr (first args) var-map))
                   (then-code (compile-expr (second args) var-map))
                   (else-code (if (third args)
                                  (compile-expr (third args) var-map)
                                  '((LOAD 0))))
                   (else-label (gensym "else"))
                   (end-label (gensym "endif")))
              (append cond-code
                      `((JZ ,else-label))
                      then-code
                      `((JMP ,end-label)
                        (LABEL ,else-label))
                      else-code
                      `((LABEL ,end-label)))))

            (t
             (let ((code '())
                   (arg-count 0))
               (dolist (arg args)
                 (setf code (append code (compile-expr arg var-map)))
                 (incf arg-count))
               (append code `((CALL ,op ,arg-count))))))))))

    (t
     (error "Expression non supportee: ~A" expr))))

;;; ---------------------------------------------------------------------------
;;; Compilation des fonctions
;;; ---------------------------------------------------------------------------

(defun compile-defun (form)
  "Compile une definition (defun ...)."
  (destructuring-bind (defun name params &rest body) form
    (declare (ignore defun))
    (let ((env (make-base-env)))
      (loop for i from 0
            for param in params
            do (setf (gethash param env) (cons :arg i)))
      (let ((code (compile-progn body env)))
        (setf code (append code '((RET))))
        (list name code)))))

;;; ---------------------------------------------------------------------------
;;; Compilation d'un programme
;;; ---------------------------------------------------------------------------

(defun compile-program (program)
  "Compile une suite de formes Lisp."
  (let ((functions '())
        (main '()))
    (dolist (form program)
      (if (and (consp form) (eq (car form) 'defun))
          (push (compile-defun form) functions)
          (setf main (append main (compile-expr form)))))
    (list :functions (nreverse functions)
          :main main)))
