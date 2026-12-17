;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 
;; This program implements an interpreter for the esoteric programming
;; language "Shishe", invented by the Esolang user "Cordership" and
;; presented on December 2nd, 2026, its hupokeimenon's designment a
;; queue-based memory, dedicated to the castaldy and attrectation of
;; signed integer numbers by adminiculum of arithmetical operations, as
;; well as input and output commerce.
;; 
;; 
;; Concept
;; =======
;; The Shishe programming language is founded upon the manipulation of
;; a queue of signed integer numbers by mediation of one-symbol
;; commands.
;; 
;; == INSTRUCTIONS: SINGLE-CHARACTER IDENTIFIERS ==
;; Behests in Shishe are expressed as singleton identifiers, each
;; enumerating an aefauld symbol.
;; 
;; The language's magnanimity for forinsecal content is restricted to
;; whitespaces as adscititious constituents only, entertaining no
;; homologation for non-command and non-whitespace entities.
;; 
;; == INTEGERS: THE TOKENS OF CURRENCY ==
;; Shishe's data type, in a vista entalented with most stringency in
;; conciseness, does not wist of any other token of currency accolent
;; to the integer type, bournless in its mickleness, and without
;; imposition concerning the polarity.
;; 
;; However, maugre with singularity in designment, ASCII characters
;; partake of a phenotypical ministry, ranked in as a parhedral mode,
;; while adminicular to the reception of user input and the issuance of
;; the same to the standard output conduit.
;; 
;; == THE MEMORY: A QUEUE OF INTEGERS ==
;; The dever appertaining to the program data's castaldy constitutes an
;; onus encumbered upon a queue of signed integer numbers.
;; 
;; 
;; Instructions
;; ============
;; A contingency of 21 members combines into the Shishe instruction
;; set's patration, its entirety a confluence of a trisulc of
;; bailiwicks, encompassing memory management, arithmetics, and
;; input/output intercourse.
;; 
;; == OVERVIEW ==
;; The following apercu's dation shall be satisfied in a requisite
;; mete of gnarity's vouchsafement concerning the language's available
;; warklumes:
;; 
;;   ------------------------------------------------------------------
;;   Command | Description
;;   ==================================================================
;;   MEMORY CASTALDY SERVICES
;;   ------------------------------------------------------------------
;;   r       | Dequeues the memory's front element and enqueues the
;;           | same, thus relocating the queue head to its rear.
;;           |---------------------------------------------------------
;;           | If the memory queue is empty at the instant of this
;;           | behest's invocation, an error of the type
;;           | "EmptyQueueError" is signaled.
;;   ------------------------------------------------------------------
;;   $       | Dequeues the memory's front element and discards thilk.
;;           |---------------------------------------------------------
;;           | If the memory queue is empty at the instant of this
;;           | behest's invocation, an error of the type
;;           | "EmptyQueueError" is signaled.
;;   ------------------------------------------------------------------
;;   0       | Enqueues the integer number zero  (0) into the memory.
;;   ..................................................................
;;   1       | Enqueues the integer number one   (1) into the memory.
;;   ..................................................................
;;   2       | Enqueues the integer number two   (2) into the memory.
;;   ..................................................................
;;   3       | Enqueues the integer number three (3) into the memory.
;;   ..................................................................
;;   4       | Enqueues the integer number four  (4) into the memory.
;;   ..................................................................
;;   5       | Enqueues the integer number five  (5) into the memory.
;;   ..................................................................
;;   6       | Enqueues the integer number six   (6) into the memory.
;;   ..................................................................
;;   7       | Enqueues the integer number seven (7) into the memory.
;;   ..................................................................
;;   8       | Enqueues the integer number eight (8) into the memory.
;;   ..................................................................
;;   9       | Enqueues the integer number nine  (9) into the memory.
;;   ==================================================================
;;   ARITHMETICS
;;   ------------------------------------------------------------------
;;   +       | Dequeues the memory's front element, here norned "a",
;;           | subsequently dequeues the new front element, "b",
;;           | supputates the sum of (b + a), and enqueues the same
;;           | into the memory.
;;           |---------------------------------------------------------
;;           | In a pseudocode diction, it holds:
;;           |   let a <- memory.dequeue()
;;           |   let b <- memory.dequeue()
;;           |   let c <- b + a
;;           |   memory.enqueue(c)
;;           |---------------------------------------------------------
;;           | If the memory queue cannot accommodate the requisite
;;           | tally of elements, an error of the type
;;           | "EmptyQueueError" is signaled during the illicit
;;           | request.
;;   ..................................................................
;;   -       | Dequeues the memory's front element, here norned "a",
;;           | subsequently dequeues the new front element, "b",
;;           | supputates the difference of (b - a), and enqueues the
;;           | same into the memory.
;;           |---------------------------------------------------------
;;           | In a pseudocode diction, it holds:
;;           |   let a <- memory.dequeue()
;;           |   let b <- memory.dequeue()
;;           |   let c <- b - a
;;           |   memory.enqueue(c)
;;           |---------------------------------------------------------
;;           | If the memory queue cannot accommodate the requisite
;;           | tally of elements, an error of the type
;;           | "EmptyQueueError" is signaled during the illicit
;;           | request.
;;   ..................................................................
;;   *       | Dequeues the memory's front element, here norned "a",
;;           | subsequently dequeues the new front element, "b",
;;           | supputates the product of (b * a), and enqueues the same
;;           | into the memory.
;;           |---------------------------------------------------------
;;           | In a pseudocode diction, it holds:
;;           |   let a <- memory.dequeue()
;;           |   let b <- memory.dequeue()
;;           |   let c <- b * a
;;           |   memory.enqueue(c)
;;           |---------------------------------------------------------
;;           | If the memory queue cannot accommodate the requisite
;;           | tally of elements, an error of the type
;;           | "EmptyQueueError" is signaled during the illicit
;;           | request.
;;   ..................................................................
;;   /       | Dequeues the memory's front element, here norned "a",
;;           | subsequently dequeues the new front element, "b",
;;           | supputates the integer quotient of truncate(b / a), and
;;           | enqueues the same into the memory.
;;           |---------------------------------------------------------
;;           | In a pseudocode diction, it holds:
;;           |   let a <- memory.dequeue()
;;           |   let b <- memory.dequeue()
;;           |   let c <- truncate(b / a)
;;           |   memory.enqueue(c)
;;           |---------------------------------------------------------
;;           | If the memory queue cannot accommodate the requisite
;;           | tally of elements, an error of the type
;;           | "EmptyQueueError" is signaled during the illicit
;;           | request.
;;   ..................................................................
;;   %       | Dequeues the memory's front element, here norned "a",
;;           | subsequently dequeues the new front element, "b",
;;           | supputates the remainder of (b modulo a), and enqueues
;;           | the same into the memory.
;;           |---------------------------------------------------------
;;           | In a pseudocode diction, it holds:
;;           |   let a <- memory.dequeue()
;;           |   let b <- memory.dequeue()
;;           |   let c <- b modulo a
;;           |   memory.enqueue(c)
;;           |---------------------------------------------------------
;;           | If the memory queue cannot accommodate the requisite
;;           | tally of elements, an error of the type
;;           | "EmptyQueueError" is signaled during the illicit
;;           | request.
;;   ==================================================================
;;   INPUT AND OUTPUT COMMUNICATION
;;   ------------------------------------------------------------------
;;   >       | Queries the standard input conduit for a character and
;;           | enqueues its ASCII code into the memory.
;;   ..................................................................
;;   <       | Queries the standard input conduit for a signed or
;;           | unsigned integer number and enqueues the same into the
;;           | memory.
;;   ..................................................................
;;   v       | Dequeues the memory's front element and prints the
;;           | character whose ASCII code concurs with the same to the
;;           | standard output conduit.
;;           |---------------------------------------------------------
;;           | If the memory queue is empty at the instant of this
;;           | behest's invocation, an error of the type
;;           | "EmptyQueueError" is signaled.
;;   ..................................................................
;;   ^       | Dequeues the memory's front element and prints the same
;;           | in its verbatim numeric value to the standard output
;;           | conduit.
;;           |---------------------------------------------------------
;;           | If the memory queue is empty at the instant of this
;;           | behest's invocation, an error of the type
;;           | "EmptyQueueError" is signaled.
;;   ------------------------------------------------------------------
;; 
;; 
;; Implementation
;; ==============
;; This interpreter's implementation limns an effort actuated in the
;; programming language Common Lisp, its actual program execution stage
;; an immediacy applies upon the accoutred Shishe source code string;
;; while the underlying memory queue develops from the "tail-consing"
;; concept as its entheus.
;; 
;; == THE QUEUE: IMPLEMENTED AS A LIST NAITING TAIL-CONSING ==
;; The dever involving the memory queue's representation constitutes a
;; parcery onto a simple list, its natural deficiency anent insertions
;; at the rear, as imposed by the "enqueue" operation, enjoying an
;; melioration by mediation of the "tail-consing" principle.
;; 
;; As a warklume to this entelechy's gendrure, a separate pointer to
;; the list's desinent cons cell is maintained, being updated upon each
;; insertion.
;; 
;; --------------------------------------------------------------------
;; 
;; Author: Kaveh Yousefi
;; Date:   2026-12-14
;; 
;; Sources:
;;   [esolang:2026:Shishe]
;;   The Esolang contributors, "Shishe", December 3rd, 2026
;;   URL: "https://esolangs.org/wiki/Shishe"
;; 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Declaration of the bespoke types.                            -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftype tail-pointer ()
  "The ``tail-pointer'' type defines a tail pointer in the context of
   the \"tconc\" data structure, an extension of the simple list data
   type autochthonous to Common Lisp, valorized through a constantly
   maintained and updated reference to the desinent cons cell, thilk is
   usually yclept the \"tail pointer\"."
  '(or (cons integer null)
       (cons integer (cons integer null))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the bespoke condition types.               -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-condition Empty-Queue-Error (error)
  ()
  (:report "You cannot remove from an empty queue.")
  (:documentation
    "The ``Empty-Queue-Error'' condition type serves in the ministry
     of an apprizal concerning the attempt to remove an element from a
     queue empight in a state of vacancy."))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the class "Queue".                         -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass Queue ()
  ((head
    :initform      (cons 0 NIL)
    :type          list
    :documentation "The list entailing the queue's nodes, the foremost
                    among these enstates a sentinel, serving chiefly as
                    an anchor to both the actual data conses' entry
                    point, and the TAIL's inchoate reference target.")
   (tail
    :type          tail-pointer
    :documentation "A reference to the desinent cons (node) in the HEAD
                    list, utible for efficient insertions at the
                    rear."))
  (:documentation
    "The ``Queue'' class limns the wike's pernor anent a first in,
     first out data structure's furnishment, its guise's substratum the
     \"tconc\" principle: an extension of the Common Lisp list structure
     by a tail pointer which, referencing at any time the underlying
     sequence's desinent cons cell, capacitates efficient insertions at
     the rear position."))

;;; -------------------------------------------------------

(defmethod initialize-instance :after ((queue Queue) &key)
  "Initializes the QUEUE's tail pointer to its head cons and returns no
   value."
  (declare (type Queue queue))
  (with-slots (head tail) queue
    (declare (type list         head))
    (declare (type tail-pointer tail))
    (setf tail (last head)))
  (values))

;;; -------------------------------------------------------

(defun prepare-an-empty-queue ()
  "Creates and returns an initially vacant ``Queue''."
  (the Queue
    (make-instance 'Queue)))

;;; -------------------------------------------------------

(defun queue-is-empty-p (queue)
  "Determines whether the QUEUE is empty, returning on confirmation a
   ``boolean'' value of ``T'', otherwise ``NIL''."
  (declare (type Queue queue))
  (the boolean
    (null
      (rest
        (slot-value queue 'head)))))

;;; -------------------------------------------------------

(defun enqueue (queue new-element)
  "Inserts the NEW-ELEMENT at the QUEUE's rear and returns no value."
  (declare (type Queue   queue))
  (declare (type integer new-element))
  (with-slots (tail) queue
    (declare (type tail-pointer tail))
    (let ((new-node (cons new-element NIL)))
      (declare (type (cons integer null) new-node))
      (setf (rest tail) new-node)
      (setf tail        (rest tail))))
  (values))

;;; -------------------------------------------------------

(defun dequeue (queue)
  "Removes and returns the element at the QUEUE's front.
   ---
   If the QUEUE is empty at the instant of this operation's invocation,
   an error of the type ``Empty-Queue-Error'' is signaled."
  (declare (type Queue queue))
  (the integer
    (if (queue-is-empty-p queue)
      (error 'Empty-Queue-Error)
      (with-slots (head) queue
        (declare (type list head))
        (setf head (rest head))
        (first head)))))

;;; -------------------------------------------------------

(defun dequeue-two-elements (queue)
  "Removes two elements from the QUEUE's front and returns two values:
     (1) The second element removed from the QUEUE.
     (2) The first  element removed from the QUEUE.
   ---
   If the QUEUE cannot accommodate the requisite accompt of elements at
   the instant of this operation's invocation, an error of the type
   ``Empty-Queue-Error'' is signaled during the illicit request."
  (declare (type Queue queue))
  (the (values integer integer)
    (let ((a (dequeue queue))
          (b (dequeue queue)))
      (declare (type integer a))
      (declare (type integer b))
      (values b a))))

;;; -------------------------------------------------------

(defmethod print-object ((queue Queue) (stream T))
  (declare (type Queue  queue))
  (declare (type stream stream))
  (format stream "(Queue~@[ ~{~d~^, ~}~])"
    (rest
      (slot-value queue 'head)))
  (the Queue queue))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the character operations.                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun whitespace-character-p (candidate)
  "Determines whether the CANDIDATE represents a whitespace character,
   returning on confirmation a ``boolean'' value of ``T'', otherwise
   ``NIL''."
  (declare (type character candidate))
  (the boolean
    (not (null
      (find (char-code candidate) '(9 10 11 12 13 32) :test #'=)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the interpreter.                           -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun interpret-the-Shishe-code (code)
  "Interprets the piece of Shishe source CODE and returns no value."
  (declare (type string code))
  (let ((memory (prepare-an-empty-queue)))
    (declare (type Queue memory))
    
    (loop for current-command of-type character across code do
      (case current-command
        
        ;; Memory management services:
        (#\r
          (enqueue memory
            (dequeue memory)))
        ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
          (enqueue memory
            (digit-char-p current-command)))
        (#\$
          (dequeue memory))
        
        ;; Input and output facilities:
        (#\>
          (format        *query-io* "Please enter an ASCII character: ")
          (finish-output *query-io*)
          (enqueue memory
            (char-code
              (read-char *query-io*)))
          (clear-input *query-io*))
        (#\<
          (format        *query-io* "Please enter an integer number: ")
          (finish-output *query-io*)
          (enqueue memory
            (parse-integer
              (read-line *query-io*)))
          (clear-input *query-io*))
        (#\^
          (format *query-io* "~&~d"
            (dequeue memory))
          (finish-output *query-io*))
        (#\v
          (format *query-io* "~c"
            (code-char
              (dequeue memory)))
          (finish-output *query-io*))
        
        ;; Arithmetical operations:
        (#\+
          (enqueue memory
            (multiple-value-call #'+
              (dequeue-two-elements memory))))
        (#\-
          (enqueue memory
            (multiple-value-call #'-
              (dequeue-two-elements memory))))
        (#\*
          (enqueue memory
            (multiple-value-call #'*
              (dequeue-two-elements memory))))
        (#\/
          (enqueue memory
            (multiple-value-call #'truncate
              (dequeue-two-elements memory))))
        (#\%
          (enqueue memory
            (multiple-value-call #'rem
              (dequeue-two-elements memory))))
        
        ;; Orra tokens.
        (otherwise
          (unless (whitespace-character-p current-command)
            (error
              "The character \"~c\" does not represent a valid Shishe ~
               token."
              current-command))))))
  
  (values))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Test cases.                                                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Print the message "Hello, World!" to the standard output conduit.
(interpret-the-Shishe-code
  "98*v     54*5*1+v 34*9*v   34*9*v 49*1+3*v 25*1+4*v 48*v
   47*1+3*v 49*1+3*v 49*2+3*v 34*9*v 54*5*v   52*1+3*v")

;;; -------------------------------------------------------

;; The "A+B problem": input two integer numbers and print their sum.
(interpret-the-Shishe-code "<<+^")
