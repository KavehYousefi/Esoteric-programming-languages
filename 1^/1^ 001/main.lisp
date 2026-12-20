;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 
;; This program implements an interpreter for the esoteric programming
;; language "1^", in its desinent feasible form, invented by the Esolang
;; user "Gaham" and presented on September 9th, 2024, its kenspeckle
;; conception a stack of decimal digits' attrectation by line-based
;; programs, its contingency dispanding across memory management and
;; control flow governance.
;; 
;; 
;; Concept
;; =======
;; The 1^ programming language constitutes a specimen whose conformation
;; is edified one or more code lines, the warklumes ostending a
;; dedication to a stack of decimal digits' castaldy, with a compass
;; incorporating memory management and control flow duction.
;; 
;; The 1^ programming language, also yclept "M-80 Architecture", wists
;; of several diverting renditions, the most complete one of which
;; registers its developmental ultimity on September 9th, 2024, upon
;; the same this interpreter is founded.
;; 
;; == A 1^ PROGRAM: A CATENA OF LINES ==
;; A 1^'s designment ensues from the partage into lines, each such a
;; commorancy to zero or more instructions.
;; 
;; The participation of non-operative tokens enjoys a tolerance meted
;; with owelty in homologation and neglect.
;; 
;; == THE MEMORY: A STACK OF DECIMAL DIGITS ==
;; The pernancy of the data castaldy's wike constitutes in this language
;; a stack's assignment, the tokens of this labor a decimal digits, that
;; is, integral numbers desumed from the closed interval [0, 9].
;; 
;; 
;; Instructions
;; ============
;; A cardinality of 15 members accomplishes the 1^ instruction set's
;; patration, its bailiwicks bifurcating into data insertion and control
;; flow conduction.
;; 
;; == OVERVIEW ==
;; A requisite mete of nortelry's adhibition anent the language's
;; operative avails shall be the following apercu's dation:
;; 
;;   ------------------------------------------------------------------
;;   Command | Description
;;   --------+---------------------------------------------------------
;;   0       | Pushes the number zero  (0) onto the memory stack.
;;   ..................................................................
;;   1       | Pushes the number one   (1) onto the memory stack.
;;   ..................................................................
;;   2       | Pushes the number two   (2) onto the memory stack.
;;   ..................................................................
;;   3       | Pushes the number three (3) onto the memory stack.
;;   ..................................................................
;;   4       | Pushes the number four  (4) onto the memory stack.
;;   ..................................................................
;;   5       | Pushes the number five  (5) onto the memory stack.
;;   ..................................................................
;;   6       | Pushes the number six   (6) onto the memory stack.
;;   ..................................................................
;;   7       | Pushes the number seven (7) onto the memory stack.
;;   ..................................................................
;;   8       | Pushes the number eight (8) onto the memory stack.
;;   ..................................................................
;;   9       | Pushes the number nine  (9) onto the memory stack.
;;   ..................................................................
;;   >       | Pops the memory's top element, here nevened "a", and
;;           | subsequently removes the new top element, "b"; if it
;;           | holds: a > b, advances as usual; otherwise skips the
;;           | next command.
;;           |---------------------------------------------------------
;;           | In a pseudocode diction, it holds:
;;           |   let a <- stack.pop()
;;           |   let b <- stack.pop()
;;           |   if not (a > b) then
;;           |     skip the next command
;;           |   end if
;;   ..................................................................
;;   <       | Pops the memory's top element, here nevened "a", and
;;           | subsequently removes the new top element, "b"; if it
;;           | holds: a < b, advances as usual; otherwise skips the
;;           | next command.
;;           |---------------------------------------------------------
;;           | In a pseudocode diction, it holds:
;;           |   let a <- stack.pop()
;;           |   let b <- stack.pop()
;;           |   if not (a < b) then
;;           |     skip the next command
;;           |   end if
;;   ..................................................................
;;   =       | Pops the memory's top element, here nevened "a", and
;;           | subsequently removes the new top element, "b"; if it
;;           | holds: a = b, advances as usual; otherwise skips the
;;           | next command.
;;           |---------------------------------------------------------
;;           | In a pseudocode diction, it holds:
;;           |   let a <- stack.pop()
;;           |   let b <- stack.pop()
;;           |   if not (a = b) then
;;           |     skip the next command
;;           |   end if
;;   ..................................................................
;;   n       | Relocates the instruction pointer (IP) to the start of
;;           | the next line below.
;;   ..................................................................
;;   |       | Immediately halts the program.
;;   ------------------------------------------------------------------
;; 
;; 
;; Implementation
;; ==============
;; This interpreter's implementation constitutes an effort actuated in
;; the programming language Common Lisp, the causata's entelechy a
;; response to the furnished 1^ source code string's immediate
;; processing.
;; 
;; --------------------------------------------------------------------
;; 
;; Author: Kaveh Yousefi
;; Date:   2026-12-19
;; 
;; Sources:
;;   [esolang:2025:M-80Architecture]
;;   The Esolang contributors, "M-80 Architecture", July 27th, 2025
;;   URL: "https://esolangs.org/w/
;;         index.php?title=M-80_Architecture&oldid=162267"
;;   Notes:
;;     - The desinent complete and sensible standard description of the
;;       hitherto deprecated 1^ programming language, also norned
;;       "M-80 Architecture".
;;     - Subsequent versions introduce merely partially developed and
;;       abortive ruminations.
;;   
;;   [gaham:2026:esolangingaia]
;;   gaham,
;;     "TvCodeEvelution/Other/Gaia/esolangingaia.py at main
;;      - Thevitebsk/TvCodeEvelution - GitHub",
;;     July 30th, 2026
;;   URL: "https://github.com/Thevitebsk/TvCodeEvelution/blob/main/
;;         Other/Gaia/esolangingaia.py"
;;   Notes:
;;     - An implementation of the 1^ programming language by the
;;       language's original author in Python.
;; 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Declaration of the bespoke types.                            -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftype list-of (&optional (element-type '*))
  "The ``list-of'' type defines a linked list the componency of whom is
   edified upon an arbitrary mountenance of elements, everichon among
   these subsuming into the ELEMENT-TYPE, for thilk imposes the generic
   sentinel ``*'' its default."
  (let ((predicate (gensym)))
    (declare (type symbol predicate))
    (setf (symbol-function predicate)
      #'(lambda (candidate)
          (declare (type T candidate))
          (and
            (listp candidate)
            (every
              #'(lambda (probed-element)
                  (declare (type T probed-element))
                  (typep probed-element element-type))
              (the list candidate)))))
    `(satisfies ,predicate)))

;;; -------------------------------------------------------

(deftype integer-stack ()
  "The ``integer-stack'' type defines a linked-list-based stack whose
   accommodation is devoted to the castaldy of zero or more decimal
   digits."
  '(list-of (integer 0 9)))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the bespoke condition types.               -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-condition Empty-Stack-Error (error)
  ()
  (:report "The memory stack is empty and cannot provide elements.")
  (:documentation
    "The ``Empty-Stack-Error'' condition type serves in the apprizal
     about an anomalous circumstance the etiology of whom is begotten
     from the illicit attempt to remove an element from the empty
     memory stack."))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the logical operations.                    -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun resolve-to-a-boolean-value (object)
  "Interprets the OBJECT in its ministry as a \"generalized boolean\"
   and returns a veridicous Boolean tantamount thereof, producing for a
   non-``NIL'' input a ``boolean'' value of ``T''; otherwise, for a
   ``NIL'' OBJECT, responds with ``NIL'' itself."
  (declare (type T object))
  (the T
    (not (null object))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the character operations.                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type base-char +NULL-CHARACTER+))

;;; -------------------------------------------------------

(defconstant +NULL-CHARACTER+
  (code-char 0)
  "Furnishes the \"null character\", identified by the ASCII code of
   zero (0), in a global constant's guise, this diorism's vindication
   being located in the vouch of its implementation-independent
   recognition.")



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the string operations.                     -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun concatenate-the-lines (lines)
  "Creates and returns a fresh simple string by concatenating the LINES,
   each twissel of subsequent members being spliced by a single newline
   character."
  (declare (type (list-of string) lines))
  (the simple-string
    (coerce
      (format NIL "~{~a~^~%~}" lines)
      'simple-string)))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the instruction test operations.           -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type (simple-array standard-char (15)) +IDENTIFIERS+))

;;; -------------------------------------------------------

(defconstant +IDENTIFIERS+ "0123456789><=|n"
  "Enumerates the recognized 1^ instruction identifiers in a global
   constant.")

;;; -------------------------------------------------------

(defun instruction-name-p (candidate)
  "Determines whether the CANDIDATE tallies among the recognized 1^
   instruction identifiers, returning on confirmation a ``boolean''
   value of ``T'', otherwise ``NIL''."
  (declare (type character candidate))
  (the boolean
    (resolve-to-a-boolean-value
      (find candidate +IDENTIFIERS+ :test #'char=))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the program execution operations.          -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type string    *current-line*))
(declaim (type fixnum    *line-number*))
(declaim (type fixnum    *ip*))
(declaim (type boolean   *line-is-exhausted-p*))
(declaim (type boolean   *program-has-halted-p*))
(declaim (type character *current-token*))

;;; -------------------------------------------------------

(defparameter *current-line* ""
  "The most recently obtained line from the processed 1^ program as a
   string.")

(defparameter *line-number* 0
  "The one-based current line number.")

(defparameter *ip* 0
  "The zero-based index of the contemporaneously processed column into
   the ``*current-line*''.")

(defparameter *line-is-exhausted-p* NIL
  "Determines whether the content of the ``*current-line*'' has been
   enkerly processed.")

(defparameter *program-has-halted-p* NIL
  "Determines whether all lines comprising the 1^ program have been
   processed, thus rendering the program completed.")

(defparameter *current-token* +NULL-CHARACTER+
  "The character referenced by the instruction pointer (``*ip*'') in
   the ``*current-line*''.")

;;; -------------------------------------------------------

(defun reset-the-program-state ()
  "Resets the program to its state of inchoacy and returns no value."
  (psetf
    *ip*                   0
    *line-number*          0
    *line-is-exhausted-p*  NIL
    *program-has-halted-p* NIL
    *current-token*        +NULL-CHARACTER+)
  (values))

;;; -------------------------------------------------------

(defun update-the-current-token ()
  "Updates the ``*current-token*'' global variable based upon the
   status of the ``*current-line*'' and returns no value."
  (setf *current-token*
    (if *line-is-exhausted-p*
      +NULL-CHARACTER+
      (char *current-line* *ip*)))
  (values))

;;; -------------------------------------------------------

(defun clear-the-current-line-from-superfluous-characters ()
  "Purges from the ``*current-line*'' any non-instruction content and
   returns no value."
  (setf *current-line*
    (delete-if-not #'instruction-name-p *current-line*))
  (values))

;;; -------------------------------------------------------

(defun update-the-current-line-state ()
  "Updates the global variables pertinent to the conformation of the
   ``*current-line*'' and returns no valeu."
  (setf *line-is-exhausted-p*
    (not (array-in-bounds-p *current-line* *ip*)))
  (unless *line-is-exhausted-p*
    (clear-the-current-line-from-superfluous-characters))
  (update-the-current-token)
  (values))

;;; -------------------------------------------------------

(defun read-the-next-program-line (source)
  "Consumes the next line from the SOURCE stream, updates the pertinent
   global variables, and returns no value."
  (declare (type string-stream source))
  (let ((next-line (read-line source NIL NIL)))
    (declare (type (or null string) next-line))
    (cond
      (next-line
        (psetf
          *current-line* next-line
          *ip*           0)
        (incf *line-number*)
        (update-the-current-line-state))
      (T
        (setf *program-has-halted-p* T))))
  (values))

;;; -------------------------------------------------------

(defun advance-the-instruction-pointer ()
  "Increments the instruction pointer (``*ip*''), updates the pertinent
   global variables, and returns no value.
   ---
   Please heed that this operation does not perge to the next line if
   the current one is exhausted."
  (incf *ip*)
  (update-the-current-line-state)
  (values))

;;; -------------------------------------------------------

(defun advance-to-the-next-character (source)
  "Perges the instruction pointer (``*ip*'') to the next command in the
   SOURCE, contingently moving through subsequent program lines, and
   returns no value."
  (declare (type string-stream source))
  (advance-the-instruction-pointer)
  (when *line-is-exhausted-p*
    (loop
      until *program-has-halted-p*
      if *line-is-exhausted-p* do
        (read-the-next-program-line source)
      else do
        (loop-finish)))
  (values))

;;; -------------------------------------------------------

(defun skip-the-next-instruction (source)
  "Expected to be empight on a conditional execution instruction, perges
   ayond the same, skips the subsequent command in the SOURCE, and
   returns no value."
  (declare (type string-stream source))
  (advance-to-the-next-character source)
  (unless *program-has-halted-p*
    (advance-to-the-next-character source))
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the program memory operations.             -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type integer-stack *stack*))

;;; -------------------------------------------------------

(defparameter *stack* NIL
  "Represents the memory as a linked-list-based stack of decimal
   digits.")

;;; -------------------------------------------------------

(defun push-onto-the-stack (new-element)
  "Pushes the NEW-ELEMENT onto the memory stack and returns no value."
  (declare (type (integer 0 9) new-element))
  (push new-element *stack*)
  (values))

;;; -------------------------------------------------------

(defun pop-from-the-stack ()
  "Removes and returns the top element from the memory's stack.
   ---
   If the stack is empty at the instant of this operation's invocation,
   an error of the type ``Empty-Stack-Error'' is signaled."
  (the (integer 0 9)
    (or (pop *stack*)
        (error 'Empty-Stack-Error))))

;;; -------------------------------------------------------

(defun clear-the-stack ()
  "Restores the memory to its pristine estate of vacuity and returns no
   value."
  (setf *stack* NIL)
  (values))

;;; -------------------------------------------------------

(defun print-the-stack ()
  "Prints the memory's content to the standard output conduit and
   returns no value."
  (if *stack*
    (format T "~&Stack: [top> ~{~d~^, ~} <bottom]" *stack*)
    (format T "~&The stack is empty."))
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the interpreter.                           -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun interpret-the-1^-code (code)
  "Interprets the piece of 1^ source CODE, concludes with printing the
   stack content at its desinence, and returns no value."
  (declare (type string code))
  (reset-the-program-state)
  (clear-the-stack)
  (with-input-from-string (source code)
    (declare (type string-stream source))
    (read-the-next-program-line source)
    (loop until *program-has-halted-p* do
      (case *current-token*
        ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
          (push-onto-the-stack (digit-char-p *current-token*)))
        (#\>
          (unless (> (pop-from-the-stack) (pop-from-the-stack))
            (skip-the-next-instruction source)))
        (#\<
          (unless (< (pop-from-the-stack) (pop-from-the-stack))
            (skip-the-next-instruction source)))
        (#\=
          (unless (= (pop-from-the-stack) (pop-from-the-stack))
            (skip-the-next-instruction source)))
        (#\n
          (read-the-next-program-line source))
        (#\|
          (setf *program-has-halted-p* T))
        (otherwise
          NIL))
      (advance-to-the-next-character source)))
  (print-the-stack)
  (values))

;;; -------------------------------------------------------

(defun interpret-the-1^-code-lines (&rest lines)
  "Concatenates the 1^ code LINES, executes the resulting program,
   concludes with printing the stack content at its desinence, and
   returns no value."
  (declare (type (list-of string) lines))
  (interpret-the-1^-code
    (concatenate-the-lines lines))
  (values))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Test cases.                                                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(interpret-the-1^-code "32>|4")

;;; -------------------------------------------------------

;; Ostend the relational operations and the navigation betwixt lines
;; naiting a case switch simulation:
;;   Case 1: If 5 > 9, then push 1 onto the stack.
;;   Case 2: If 5 = 9, then push 2 onto the stack.
;;   Case 3: If 5 < 9, then push 3 onto the stack.
;; This program will, sensibly, terminate with the value 3 on the stack,
;; as it holds: 5 < 9.
(interpret-the-1^-code-lines
  "95>1n"
  "95=2n"
  "95<3")
