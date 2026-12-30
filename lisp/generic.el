;;; generic.el --- generic functions, classes and advice  -*- lexical-binding: t; -*-

;; What `cl-defgeneric', `cl-defmethod', `cl-defstruct' and `defclass' need when
;; they run (src/elisp_macros.c says what they become), and nadvice.

;;; Code:

;;;; Structures

(defun elisp--define-structure (name parent slots)
  "Remember that the structure NAME includes PARENT and has SLOTS, all of them."
  (put name 'cl--parent parent)
  (put name 'cl--slots slots))

(defun elisp--structure-slots (name) (get name 'cl--slots))

(defun elisp--structure-type (object)
  "The name of the structure or class that OBJECT is one of, or nil."
  (and (recordp object) (> (length object) 0)
       (let ((name (aref object 0)))
         (and name (symbolp name) (or (get name 'cl--slots) (get name 'elisp--class)) name))))

(defun elisp--structure-p (object name)
  (let ((type (and (recordp object) (> (length object) 0) (aref object 0))))
    (if (eq type name) t
      (and type (symbolp type) (memq name (elisp--ancestors type)) t))))

(defun elisp--ancestors (type)
  "TYPE and what it is derived from, the nearest first."
  (let ((parents (or (get type 'elisp--parents)
                     (and (get type 'cl--parent) (list (get type 'cl--parent))))))
    (cons type (delete-dups (apply #'append (mapcar #'elisp--ancestors parents))))))

(defun cl-struct-slot-info (type)
  (cons '(cl-tag-slot) (mapcar #'ensure-list (elisp--structure-slots type))))
(defun cl-struct-slot-offset (type slot)
  (let ((at 1) (slots (elisp--structure-slots type)))
    (while (and slots (not (eq slot (if (consp (car slots)) (car (car slots)) (car slots)))))
      (setq at (1+ at) slots (cdr slots)))
    (if slots at (error "struct %s has no slot %s" type slot))))
(defun cl-struct-slot-value (type slot object)
  (aref object (cl-struct-slot-offset type slot)))
(defun cl-struct-slot-value--set (type slot object value)
  (aset object (cl-struct-slot-offset type slot) value))

;;;; Generic functions

(defconst elisp--type-order
  '(null boolean keyword symbol fixnum bignum integer float number character
    string vector array list sequence cons marker buffer window frame process
    hash-table subr function atom)
  "Types that methods can be for, special ones before those that include them.")

(defvar elisp--generic-methods (make-hash-table :test 'eq)
  "For each generic function its methods, lists
((QUALIFIER SPECIALIZERS EXTRA) CONTEXT FUNCTION DOC).")

(defun elisp--add-method (name key context function doc extra)
  (let ((key (append key (list extra))))
    (puthash name
             (cons (list key context function doc)
                   (seq-remove (lambda (method) (equal (car method) key))
                               (gethash name elisp--generic-methods)))
             elisp--generic-methods))
  name)

(defun elisp--place-in (list item more)
  "The place of ITEM in LIST, counted from MORE, or nil."
  (let ((at more) (rest list))
    (while (and rest (not (eq (car rest) item)))
      (setq at (1+ at) rest (cdr rest)))
    (if rest at)))

(defun elisp--list-specializer-rank (object kind what all)
  "The rank of OBJECT for the specializer (KIND WHAT ...), whose rest is ALL."
  (cond ((eq kind 'eql) (if (eql object what) 0))
        ((eq kind 'member) (if (memql object all) 0))
        ((eq kind 'head) (if (and (consp object) (eql (car object) what)) 1))
        ((eq kind 'derived-mode) (elisp--place-in (elisp--mode-ancestors object) what 0))
        ((eq kind 'subclass) (elisp--place-in (elisp--ancestors object) what 0))))

(defun elisp--specializer-rank (object specializer)
  "How closely OBJECT is what SPECIALIZER says, 0 best, or nil if it is not."
  (if (consp specializer)
      (let ((what (nth 1 specializer)))
        (elisp--list-specializer-rank
         object (car specializer)
         (if (and (consp what) (eq (car what) 'quote)) (nth 1 what) what)
         (cdr specializer)))
    (let ((type (elisp--structure-type object)))
      (cond ((eq specializer t) 1000)
            ((and type (elisp--place-in (elisp--ancestors type) specializer 2)))
            ((and type (memq specializer '(cl-structure-object structure-object record))) 90)
            ((and (memq specializer elisp--type-order) (cl-typep object specializer))
             (elisp--place-in elisp--type-order specializer 100))))))

(defun elisp--mode-ancestors (mode)
  (let ((result nil))
    (while (and mode (symbolp mode))
      (setq result (cons mode result) mode (get mode 'derived-mode-parent)))
    (nreverse result)))

(defun elisp--method-ranks (method arguments)
  "How closely METHOD fits ARGUMENTS: a list, one rank for each, or nil."
  (let ((ranks nil) (ok t) (types (nth 1 (car method))))
    (when (nth 1 method)
      (dolist (context (funcall (nth 1 method)))
        (let ((rank (and ok (elisp--specializer-rank (car context) (cdr context)))))
          (if rank (setq ranks (cons rank ranks)) (setq ok nil)))))
    (while (and ok types)
      (let ((rank (if (eq (car types) t) 1000
                    (elisp--specializer-rank (car arguments) (car types)))))
        (if rank (setq ranks (cons rank ranks)) (setq ok nil)))
      (setq types (cdr types) arguments (cdr arguments)))
    (and ok (or (nreverse ranks) '(1000)))))

(defun elisp--ranks-before-p (a b)
  (while (and a b (= (car a) (car b))) (setq a (cdr a) b (cdr b)))
  (cond ((and a b) (< (car a) (car b)))
        (t (and a (not b)))))

(defun elisp--applicable-methods (name arguments)
  "The methods of NAME for ARGUMENTS, the most special one first."
  (let ((found nil))
    (dolist (method (gethash name elisp--generic-methods))
      (let ((ranks (elisp--method-ranks method arguments)))
        (when ranks (push (cons ranks method) found))))
    (mapcar #'cdr (if (cdr found)
                      (sort (nreverse found)
                            (lambda (a b)
                              (if (equal (car a) (car b))
                                  (and (nth 2 (car (cdr a))) (not (nth 2 (car (cdr b)))))
                                (elisp--ranks-before-p (car a) (car b)))))
                    found))))

(defun elisp--call-methods (name around before primary after arguments)
  "Call the methods of NAME in their order with ARGUMENTS."
  (cond
   (around
    (elisp--call-method name around arguments
                        (lambda (rest)
                          (elisp--call-methods name (cdr around) before primary after rest))
                        t))
   (before
    (dolist (method before) (apply (nth 2 method) nil arguments))
    (elisp--call-methods name nil nil primary after arguments))
   (after
    (prog1 (elisp--call-methods name nil nil primary nil arguments)
      (dolist (method (reverse after)) (apply (nth 2 method) nil arguments))))
   (primary
    (elisp--call-method name primary arguments
                        (lambda (rest)
                          (elisp--call-methods name nil nil (cdr primary) nil rest))
                        (cdr primary)))
   (t (signal 'cl-no-applicable-method (cons name arguments)))))

(defun elisp--call-method (_name methods arguments next more)
  "Call the first of METHODS; NEXT calls the others, if there are MORE."
  (apply (nth 2 (car methods))
         (lambda (&rest given)
           (if (equal given '(elisp--next-method-p)) (and more t)
             (funcall next (or given arguments))))
         arguments))

(defun elisp--call-generic (name arguments)
  (let ((methods (elisp--applicable-methods name arguments)))
    (if (and methods (not (seq-some (lambda (method) (car (car method))) methods)))
        (elisp--call-methods name nil nil methods nil arguments)
      (let ((kind (lambda (qualifier)
                    (seq-filter (lambda (method) (eq (car (car method)) qualifier)) methods))))
        (elisp--call-methods name (funcall kind :around) (funcall kind :before)
                             (funcall kind nil) (funcall kind :after) arguments)))))

(defun cl-find-method (name qualifiers specializers)
  (seq-find (lambda (method)
              (equal (take 2 (car method)) (list (car qualifiers) specializers)))
            (gethash name elisp--generic-methods)))
(defun cl-no-applicable-method (name &rest arguments)
  (signal 'cl-no-applicable-method (cons name arguments)))

;;;; Classes

(defun elisp--define-class (name parents slots)
  "Make the class NAME with SLOTS, each a list (NAME KEYWORD DEFAULT-FUNCTION)."
  (let ((all slots))
    (dolist (parent parents)
      (dolist (slot (get parent 'elisp--class-slots))
        (unless (assq (car slot) all) (setq all (append all (list slot))))))
    (put name 'elisp--class t)
    (put name 'elisp--parents parents)
    (put name 'elisp--class-slots all)))

(defun find-class (name &optional _error) (and (get name 'elisp--class) name))
(defun class-p (name) (and (symbolp name) (get name 'elisp--class) t))
(defun eieio-object-p (object)
  (let ((type (elisp--structure-type object))) (and type (class-p type))))
(defun eieio-object-class (object) (aref object 0))
(defun eieio-object-class-name (object) (aref object 0))
(defun object-of-class-p (object class) (elisp--structure-p object class))
(defun child-of-class-p (child class) (and (memq class (elisp--ancestors child)) t))
(defun same-class-p (object class) (eq (elisp--structure-type object) class))

(defun elisp--slot-index (object slot)
  (let ((at 1) (slots (get (aref object 0) 'elisp--class-slots)))
    (while (and slots (not (eq slot (car (car slots))))) (setq at (1+ at) slots (cdr slots)))
    (cond (slots at)
          ((get (aref object 0) 'cl--slots) (cl-struct-slot-offset (aref object 0) slot))
          (t (signal 'invalid-slot-name (list object slot))))))
(defun slot-value (object slot) (aref object (elisp--slot-index object slot)))
(defun eieio-oref (object slot) (slot-value object slot))
(defun set-slot-value (object slot value) (aset object (elisp--slot-index object slot) value))
(defun slot-value--set (object slot value) (set-slot-value object slot value))
(defun eieio-oset (object slot value) (set-slot-value object slot value))
(defun slot-exists-p (object slot)
  (and (assq slot (get (aref object 0) 'elisp--class-slots)) t))
(defun slot-boundp (object slot) (not (eq (slot-value object slot) 'eieio--unbound)))
(defun slot-makeunbound (object slot) (set-slot-value object slot 'eieio--unbound))

(cl-defgeneric initialize-instance (object &optional slots)
  "Set the slots of the new OBJECT as SLOTS say, a list of keywords and values.")
(cl-defmethod initialize-instance (object &optional slots)
  (while slots
    (let ((entry (seq-find (lambda (slot) (or (eq (nth 1 slot) (car slots))
                                              (eq (car slot) (car slots))))
                           (get (aref object 0) 'elisp--class-slots))))
      (unless entry (signal 'invalid-slot-name (list (aref object 0) (car slots))))
      (set-slot-value object (car entry) (nth 1 slots)))
    (setq slots (nthcdr 2 slots)))
  object)
(cl-defgeneric make-instance (type &rest slots)
  "Make an instance of CLASS with SLOTS, keywords and their values.")
(cl-defmethod make-instance (type &rest slots)
  (let ((object (apply #'record type
                       (mapcar (lambda (slot) (funcall (nth 2 slot)))
                               (get type 'elisp--class-slots)))))
    (initialize-instance object slots)
    object))

;;;; Advice

(defun elisp--advised (how function original arguments)
  "Call ORIGINAL with ARGUMENTS, changed by FUNCTION as HOW says."
  (cond
   ((eq how :around) (apply function original arguments))
   ((eq how :before) (apply function arguments) (apply original arguments))
   ((eq how :after) (prog1 (apply original arguments) (apply function arguments)))
   ((eq how :override) (apply function arguments))
   ((eq how :after-until) (or (apply original arguments) (apply function arguments)))
   ((eq how :after-while) (and (apply original arguments) (apply function arguments)))
   ((eq how :before-until) (or (apply function arguments) (apply original arguments)))
   ((eq how :before-while) (and (apply function arguments) (apply original arguments)))
   ((eq how :filter-args) (apply original (funcall function arguments)))
   ((eq how :filter-return) (funcall function (apply original arguments)))
   (t (error "Unknown kind of advice: %S" how))))

(defun elisp--call-advised (advice original arguments)
  "Call ORIGINAL with ARGUMENTS through ADVICE, a list of (HOW FUNCTION PROPS)."
  (if (null advice) (apply original arguments)
    (elisp--advised (nth 0 (car advice)) (nth 1 (car advice))
                    (lambda (&rest given) (elisp--call-advised (cdr advice) original given))
                    arguments)))

(defun elisp--advice-with (advice how function props)
  "Return ADVICE with FUNCTION added, outside of those of a smaller depth."
  (let ((depth (or (cdr (assq 'depth props)) 0)) (outer nil)
        (rest (elisp--advice-without advice function)))
    (while (and rest (< (or (cdr (assq 'depth (nth 2 (car rest)))) 0) depth))
      (setq outer (cons (car rest) outer) rest (cdr rest)))
    (append (nreverse outer) (list (list how function props)) rest)))

(defun elisp--advice-without (advice function)
  (seq-remove (lambda (entry)
                (or (equal (nth 1 entry) function)
                    (equal (cdr (assq 'name (nth 2 entry))) function)))
              advice))

(defun advice-add (symbol how function &optional props)
  "Change what the function SYMBOL does with FUNCTION, as HOW says."
  (unless (get symbol 'elisp--advice)
    (let ((form (and (commandp symbol) (or (interactive-form symbol) '(interactive)))))
      (put symbol 'elisp--unadvised (if (fboundp symbol) (symbol-function symbol)))
      (defalias symbol
        (eval (append '(lambda (&rest arguments)) (and form (list form))
                      (list (list 'elisp--call-advice-of (list 'quote symbol) 'arguments)))))))
  (put symbol 'elisp--advice
       (elisp--advice-with (get symbol 'elisp--advice) how function props))
  nil)

(defun elisp--call-advice-of (symbol arguments)
  (elisp--call-advised (get symbol 'elisp--advice)
                       (or (get symbol 'elisp--unadvised)
                           (lambda (&rest _) (signal 'void-function (list symbol))))
                       arguments))

(defun advice-remove (symbol function)
  "Remove FUNCTION from the advice of the function SYMBOL."
  (let ((advice (get symbol 'elisp--advice)))
    (when advice
      (put symbol 'elisp--advice (elisp--advice-without advice function))
      (unless (get symbol 'elisp--advice)
        (when (get symbol 'elisp--unadvised)
          (defalias symbol (get symbol 'elisp--unadvised)))
        (put symbol 'elisp--unadvised nil))))
  nil)

(defun advice-member-p (advice symbol)
  (and (seq-some (lambda (entry) (or (equal (nth 1 entry) advice)
                                     (equal (cdr (assq 'name (nth 2 entry))) advice)))
                 (get symbol 'elisp--advice))
       t))
(defun advice-mapc (function symbol)
  (dolist (entry (reverse (get symbol 'elisp--advice)))
    (funcall function (nth 1 entry) (nth 2 entry))))
(defun advice--p (_object) nil)
(defun advice--cd*r (function) function)

;; For variables the functions that were combined are found by their closure.
(defvar elisp--combined (make-hash-table :test 'eq)
  "For a function made by `add-function' the list (ADVICE ORIGINAL).")

(defun elisp--function-at (place)
  (cond ((eq (nth 1 place) 'function) (symbol-function (car place)))
        ((not (symbolp (car place))) (funcall (car place)))
        ((or (boundp (car place)) (fboundp (car place))) (symbol-value (car place)))))
(defun elisp--set-function-at (place function)
  (cond ((eq (nth 1 place) 'function) (defalias (car place) function))
        ((functionp (nth 1 place)) (funcall (nth 1 place) function))
        ((nth 1 place) (set (make-local-variable (car place)) function))
        (t (set (car place) function))))
(defun elisp--combine (advice original)
  (if (null advice) original
    (let ((function (lambda (&rest arguments) (elisp--call-advised advice original arguments))))
      (puthash function (list advice original) elisp--combined)
      function)))
(defun elisp--add-function (how place function &optional props)
  (let* ((old (elisp--function-at place)) (parts (gethash old elisp--combined)))
    (elisp--set-function-at
     place (elisp--combine (elisp--advice-with (nth 0 parts) how function props)
                           (if parts (nth 1 parts) (or old #'ignore))))))
(defun elisp--remove-function (place function)
  (let ((parts (gethash (elisp--function-at place) elisp--combined)))
    (when parts
      (elisp--set-function-at
       place (elisp--combine (elisp--advice-without (nth 0 parts) function) (nth 1 parts))))))

(provide 'cl-generic)
(provide 'eieio)
(provide 'nadvice)
(provide 'generic)
;;; generic.el ends here
