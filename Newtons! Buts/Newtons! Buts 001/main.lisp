;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 
;; This program implements an interpreter for the esoteric programming
;; language "Newtons! Buts", invented by the Esolang user
;; "WarzokERNST135" and presented on September 23rd, 2025, the
;; commorancy of its caract a scalar integer accumulator's attrectations
;; via instructions bearing agnominations of a single character's
;; dispansion.
;; 
;; 
;; Concept
;; =======
;; The "Newtons! Buts" programming language constitutes a specimen to
;; whom a foundry upon a singleton accumulator, its capacity a signed
;; integer of no mickleness' natural mears, specifies the parcery; the
;; the same forms the cynosure of instructions identified by
;; single-character agnominations.
;; 
;; 
;; Instructions
;; ============
;; The "Newtons! Buts" programming language enumerates an ennead in its
;; contingencies for operative purposes, its purview's governance a
;; trisulk ramosity into basic arithmetics, input and output commerce,
;; as well as a singularity of available iterance construct.
;; 
;; == OVERVIEW ==
;; The following apercu's cynosure shall be a requisite mete of
;; nortelry's enstatement concerning the warklumes to whom the language
;; enjoys a recipience.
;; 
;;   ------------------------------------------------------------------
;;   Command | Description
;;   ==================================================================
;;   ARITHMETICS
;;   ------------------------------------------------------------------
;;   N       | Increments the accumulator by a mountance of one (1).
;;   ..................................................................
;;   E       | Decrements the accumulator by a mountance of one (1).
;;   ..................................................................
;;   B       | Increments the accumulator by a mountance of ten (10).
;;   ..................................................................
;;   U       | Increments the accumulator by a mountance of 100.
;;   ==================================================================
;;   INPUT AND OUTPUT INTERCOURSE
;;   ------------------------------------------------------------------
;;   W       | Queries the standard input conduit for a signed or
;;           | unsigned integer number or a character and stores the
;;           | response into the accumulator in accordance with the
;;           | following imposed nomothesia:
;;           |   (1) If a signed or unsigned integer number has been
;;           |       communicated, its vallidom is assigned without
;;           |       modulation to the accumulator.
;;           |   (2) If a string compact of one or more characters has
;;           |       been committed, the first character's ASCII code
;;           |       constitutes the accumulator's new state.
;;           |   (3) Otherwise, the prompt request and evaluation
;;           |       gestion experiences an iterum actuation.
;;   ..................................................................
;;   T       | Prints the accumulator value in its verbatim numeric
;;           | form to the standard output conduit.
;;   ..................................................................
;;   O       | Prints the character whose ASCII code concurs with the
;;           | accumulator value to the standard output conduit.
;;   ==================================================================
;;   CONTROL FLOW DUCTION
;;   ------------------------------------------------------------------
;;   S       | If the accumulator value equals zero (0), moves the
;;           | instruction pointer (IP) forward to the matching "!"
;;           | command; otherwise perges as usual.
;;   ..................................................................
;;   !       | If the accumulator value does not equal zero (0), moves
;;           | the instruction pointer (IP) back to the matching "S"
;;           | command; otherwise perges as usual.
;;   ------------------------------------------------------------------
;; 
;; 
;; Implementation
;; ==============
;; This interpreter's realization constitutes an effort actuated in the
;; programming language Common Lisp; the execution itself a per saltum
;; exertion of the "Newtons! Buts" instructions' entelechy from the
;; committed source code string.
;; 
;; --------------------------------------------------------------------
;; 
;; Author: Kaveh Yousefi
;; Date:   2026-12-16
;; 
;; Sources:
;;   [esolang:2026:Newtons!Buts]
;;   The Esolang contributors, "Newtons! Buts", September 13th, 2026
;;   URL: "https://esolangs.org/wiki/Newtons!_Buts"
;; 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the type operations.                       -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro define-a-predicated-type
    (name (candidate-name &rest lambda-list)
     &body body)
  "Defines a derived type founded upon a predicate, its agnomination's
   provenance the NAME, and its formal parameters the LAMBDA-LIST's
   verbatim dation, assigning to the object of the docimasy the
   CANDIDATE-NAME, and evaluating the BODY forms with access to this
   subject, a \"generalized boolean\" value of \"true\" being construed
   as the predicate's satisfaction, while \"false\" serves to apprize
   about its incompatibility.
   ---
   If the first BODY form resolves to a string object, thilk is
   adhibited an interpretation as the thus established type's
   documentation string, and experiences a reappropriation for this
   exact purpose."
  (let ((predicate-name (gensym)))
    (declare (type symbol predicate-name))
    `(deftype ,name ,lambda-list
       ,(if (stringp (first body))
          (pop body)
          "")
       (let ((,predicate-name (gensym)))
         (declare (type symbol ,predicate-name))
         (setf (symbol-function ,predicate-name)
           #'(lambda (,candidate-name)
               (declare (type T    ,candidate-name))
               (declare (ignorable ,candidate-name))
               ,@body))
         `(satisfies ,,predicate-name)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Declaration of the bespoke types.                            -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-a-predicated-type hash-table-of
    (candidate
     &optional (key-type   '*)
               (value-type '*))
  "The ``hash-table-of'' type defines a hash table the componency of
   whom enumerates an arbitrary accompt of entries, each such a
   champarty realized by a key of the KEY-TYPE and a value subsuming
   into the VALUE-TYPE, for both imposes the generic sentinel ``*'' the
   default configuration."
  (and
    (hash-table-p candidate)
    (loop
      for current-key
        of-type T
        being the hash-keys in (the hash-table candidate)
      using
        (hash-value current-value)
      always
        (and
          (typep current-key   key-type)
          (typep current-value value-type)))))

;;; -------------------------------------------------------

(define-a-predicated-type list-of (candidate
                                   &optional (element-type '*)
                                             (size         '*))
  "The ``list-of'' type defines a list either enumerating the exact
   SIZE of elements, or, upon its omission, an arbitrary mountenance in
   its membership, each such constituent an adherent to the
   ELEMENT-TYPE, for thilk the generic sentinel ``*'' serves as the
   default configuration."
  (and
    (listp candidate)
    (or (eq size '*)
        (=  (length (the list candidate)) size))
    (loop
      for    current-element of-type T in (the list candidate)
      always (typep current-element element-type))))

;;; -------------------------------------------------------

(deftype iterance-table ()
  "The ``iterance-table'' type defines a boustrophedonic affiliation
   atwixen the loop endpoints partaking of a specific \"Newtons! Buts\"
   program, enstated by mediation of their zero-based positions into the
   source code string, with both the keys and the values woning as
   ``fixnum'' objects inwith a hash table."
  '(hash-table-of fixnum fixnum))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the logical operations.                    -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun convert-into-a-boolean-value (object)
  "Construes the OBJECT in its aspect as a \"generalized boolean\" and
   returns a veridicous Boolean paregal thereof, producing for a
   non-``NIL'' input with a ``boolean'' value of ``T''; otherwise, for
   a ``NIL'' OBJECT, responds with ``NIL'' itself."
  (declare (type T object))
  (the boolean
    (not (null object))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the character operations.                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type (list-of character 6) +WHITESPACE-CHARACTERS+))

;;; -------------------------------------------------------

(defparameter +WHITESPACE-CHARACTERS+
  (list
    (code-char  9)
    (code-char 10)
    (code-char 11)
    (code-char 12)
    (code-char 13)
    (code-char 32))
  "Enumerates the recognized whitespace characters in a list
   plasmature.")

;;; -------------------------------------------------------

(defun whitespace-character-p (candidate)
  "Determines whether the CANDIDATE partakes of a whitespace character's
   membership, returning on confirmation a ``boolean'' value of ``T'',
   otherwise ``NIL''."
  (declare (type character candidate))
  (the boolean
    (convert-into-a-boolean-value
      (find candidate +WHITESPACE-CHARACTERS+ :test #'char=))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the iterance table operations.             -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun alligate-the-jump-points (connections start-point end-point)
  "Enstates a bilateral vinculum atwixen the loop START-POINT and
   END-POINT in the CONNECTIONS table and returns no value."
  (declare (type iterance-table connections))
  (declare (type fixnum         start-point))
  (declare (type fixnum         end-point))
  (psetf
    (gethash start-point connections) end-point
    (gethash end-point   connections) start-point)
  (values))

;;; -------------------------------------------------------

(defun build-the-iterance-table-for (code)
  "Generates and returns a fresh ``iterance-table'' dedicated to the
   matching loop end points' contexture by adminiculum of their
   zero-based positions into the \"Newton! Buts\" source CODE string."
  (declare (type string code))
  (the iterance-table
    (let ((connections  (make-hash-table :test #'eql))
          (start-points NIL))
      (declare (type iterance-table   connections))
      (declare (type (list-of fixnum) start-points))
      (loop
        for current-token    of-type character across code
        and current-position of-type fixnum    from 0 by 1
        if (char= current-token #\S) do
          (push current-position start-points)
        else if (char= current-token #\!) do
          (if start-points
            (alligate-the-jump-points connections
              (pop start-points)
              current-position)
            (error
              "No matching start point exists for the loop end point ~
               at the position ~d."
              current-position))
        end
        finally
          (when start-points
            (setf start-points (nreverse start-points))
            (error
              "No matching end point~p could be detected for the ~
               start point~:p at the position~:p ~{~d~^, ~}."
              (length start-points)
              start-points))
          (return connections)))))

;;; -------------------------------------------------------

(defun locate-the-jump-target (connections point-of-departure)
  "Returns the zero-based position of the jump point empight obversely
   to the POINT-OF-DEPARTURE in the table of CONNECTIONS."
  (declare (type iterance-table connections))
  (declare (type fixnum         point-of-departure))
  (the fixnum
    (or (gethash point-of-departure connections)
        (error
          "No matching target point could be detected for the jump ~
           point at the position ~d."
          point-of-departure))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the interpreter.                           -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun interpret-the-Newton!-Buts-code (code)
  "Interprets the piece of \"Newton! Buts\" source CODE and returns no
   value."
  (declare (type string code))
  (let ((jump-points (build-the-iterance-table-for code))
        (accumulator 0))
    (declare (type iterance-table jump-points))
    (declare (type integer        accumulator))
    
    (let ((ip 0))
      (declare (type fixnum ip))
      
      (loop while (< ip (length code)) do
        (let ((current-token (char code ip)))
          (declare (type character current-token))
          (case current-token
            ;; Arithmetics:
            (#\N
              (incf accumulator 1))
            (#\E
              (decf accumulator 1))
            (#\B
              (incf accumulator 10))
            (#\U
              (incf accumulator 100))
            
            ;; Input and output intercourse:
            (#\W
              (prog ((raw-input ""))
                (declare (type string raw-input))
                query-for-an-input
                  (format T "~&Please commit an input: ")
                  (finish-output)
                  (setf raw-input (read-line NIL NIL ""))
                  (clear-input)
                  (handler-case
                    (setf accumulator (parse-integer raw-input))
                    (error ()
                      (go check-for-a-character-input)))
                  (go conclude-the-input)
                check-for-a-character-input
                  (cond
                    ((plusp (length raw-input))
                      (setf accumulator
                        (char-code
                          (char raw-input 0)))
                      (go conclude-the-input))
                    (T
                      (format T "The input ~s could not be parsed."
                        raw-input)
                      (finish-output)
                      (go query-for-an-input)))
                conclude-the-input))
            (#\T
              (format T "~&~d" accumulator)
              (finish-output))
            (#\O
              (format T "~c"
                (code-char accumulator))
              (finish-output))
            
            ;; Control flow duction:
            (#\S
              (when (zerop accumulator)
                (setf ip
                  (locate-the-jump-target jump-points ip))))
            (#\!
              (unless (zerop accumulator)
                (setf ip
                  (locate-the-jump-target jump-points ip))))
            
            ;; Orra tokens.
            (otherwise
              (unless (whitespace-character-p current-token)
                (error
                  "The character \"~c\", located at the position ~d, ~
                   is invalid."
                  current-token ip)))))
        
        (incf ip))))
  
  (values))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Test cases.                                                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Accumulative perpetual loop.
(interpret-the-Newton!-Buts-code "NSN!")

;;; -------------------------------------------------------

;; Query for a user input number and count down to inclusive one (1).
(interpret-the-Newton!-Buts-code "WSTE!")

;;; -------------------------------------------------------

;; Truth-machine.
(interpret-the-Newton!-Buts-code "WST!T")
