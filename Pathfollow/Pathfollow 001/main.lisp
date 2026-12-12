;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 
;; This program implements an interpreter for the esoteric programming
;; language "Pathfollow", invented by the Esolang user "AnotherUser05"
;; and presented on February 14th, 2024, the commorancy of its haecceity
;; a two-dimensional code grid designment inwith whose meres the
;; instruction pointer's (IP) peragration perges by mediation of track
;; symbols in the ministry of manuducents.
;; 
;; 
;; Concept
;; =======
;; The Pathfollow programming language subsumes into the specialized
;; group of two-dimensional specimens, operating on a code grid inwith
;; whose context the instruction pointer's (IP) locomotion is impounded
;; by "tracks", akin to a railroad's imposition on a train; the cynosure
;; of the program's manipulation a buffer of characters.
;; 
;; == THE PATHFOLLOW CODE: A TWO-DIMENSIONAL CHARACTER GRID ==
;; A Pathfollow program's plasmature is edified upon a two-dimensional
;; Cartesian reticulation of characters, the control flow fons et
;; origo's ponibility being the "@" symbol's vouchsafement, its
;; desinence any of the "x" characters' transpirations.
;; 
;; == THE PROGRAM STARTS WITH A DEDICATED POINT AND ORIENTATION ==
;; Empight at the execution's inchoacy at the program start point,
;; demarcated by adminiculum of the "@" symbol, the instruction pointer
;; wists of no preference in its orientation, instead relaying the
;; incipial peragration route to the available track.
;; 
;; == THE INSTRUCTION POINTER STRINGENTLY OBEYS IS CURRENT COURSE ==
;; A sequela to the motation's instigation, the instruction pointer's
;; anabasis constitutes a dependency upon the track symbols along its
;; trajectory, homologating merely such avenues which concur with the
;; contemporaneous locomotion.
;; 
;; == REDIRECTIONS' PATEFACTIONS TRANSPIRE THROUGH SPECIAL SYMBOLS ==
;; Deviations in the course ensue as particular redirection
;; instructions, either bearing a corner turn's entelechy, or a
;; conditional modulation in the orientation founded upon an integral
;; guard.
;; 
;; == THE PROGRAM TERMINATION POINT IS MARKED WITH AN "x" ==
;; Serving as the perdition to the gestion's perpetuation, the "x"
;; command establishes the point of the program execution's immediate
;; cessation.
;; 
;; == TRANSGRESSIONS AYOND THE CODE GRID MEARS ARE INTERDICTED ==
;; A Pathfollow program abstains from any forinsecal termination
;; condition's tolerance apart from the halting operation "x"; as a
;; consectary, the instruction pointer's transgression ayond the code
;; grid's admissible mears engenders an abortive error's infliction.
;; 
;; == THE MEMORY: A CHARACTER BUFFER ==
;; The wike appertaining to the data castaldy limns a bailiwick
;; concredited to a character buffer's involvement.
;; 
;; This salvatory's designment pursues a queue's simulacrum, with new
;; content, either committed in a digit's, character's, or string's
;; plasmature, experiencing an affixion to the extant membership's
;; desinence in order to form an aefauld character catena.
;; 
;; 
;; Instructions
;; ============
;; An accompt of 24 members accomplishes the Pathfollow instruction
;; set's exhaustion, the entirety's partage manifesting in such devoted
;; to the control flow's manuduction, the character buffer's
;; attrectation, and the commerce along the input and output conduits.
;; 
;; == OVERVIEW ==
;; The following apercu's cynosure shall be satisfied in a requisite
;; mete of nortelry's dation concerning the language's operative
;; features:
;; 
;;   ------------------------------------------------------------------
;;   Command | Effect
;;   ==================================================================
;;   CONTROL FLOW OPERATIONS
;;   ------------------------------------------------------------------
;;   @       | Designates the program's start point.
;;           |---------------------------------------------------------
;;           | Exactly one "@" instruction must partake of a Pathfollow
;;           | program.
;;           |---------------------------------------------------------
;;           | If a Pathfollow program does not incorporate an "@"
;;           | instruction, an error of the type
;;           | "MissingStartPointError" is signaled.
;;           |---------------------------------------------------------
;;           | If a Pathfollow program incorporates two or more "@"
;;           | instructions, an error of the type
;;           | "TooManyStartPointsError" is signaled.
;;   ..................................................................
;;   x       | Immediately terminates the program.
;;   ==================================================================
;;   NAVIGATIONAL WARKLUMES
;;   ------------------------------------------------------------------
;;   |       | Orders the instruction pointer (IP) to continue its
;;           | track vertically.
;;   ..................................................................
;;   -       | Orders the instruction pointer (IP) to continue its
;;           | track horizontally.
;;   ..................................................................
;;   <       | Designates a sinistrally dispanding one-way track.
;;   ..................................................................
;;   >       | Designates a dextrally dispanding one-way track.
;;   ..................................................................
;;   ^       | Designates an upwards dispanding one-way track.
;;   ..................................................................
;;   v       | Designates a downwards dispanding one-way track.
;;   ..................................................................
;;   +       | Designates a corner tarve around which the instruction
;;           | pointer (IP) may turn.
;;           |---------------------------------------------------------
;;           | The following nomothesia's governance applies to the
;;           | command's deportment:
;;           |   (1) If an admissible track perpendicular to the
;;           |       current instruction pointer direction exists, the
;;           |       pointer aligns with the same.
;;           |   (2) Otherwise, the track along the current direction,
;;           |       if extent, is continued.
;;           |---------------------------------------------------------
;;           | If no admissible track could be detected, an error of
;;           | the type "CulDeSackError" is signaled.
;;           |---------------------------------------------------------
;;           | If a nimiety of tracks governs the motation
;;           | contingencies, thus inflicting the anabasis with a state
;;           | of ambiguity, an error of the type "AmbiguousTrackError"
;;           | is signaled.
;;   ..................................................................
;;   ?       | Instigates a conditional track selection in accordance
;;           | with this imposed nomothesia:
;;           |   (1) If a one-way track exists, affiliated with an
;;           |       integral guard, and the buffer content equals this
;;           |       guard, the instruction pointer assumes the track's
;;           |       direction and perges ayond the guard's occupied
;;           |       tmema in the code grid.
;;           |   (2) Otherwise, if another one-way track exists,
;;           |       chooses this track.
;;           |   (3) Otherwise, chooses the remaining track.
;;           |---------------------------------------------------------
;;           | If no admissible track could be detected, an error of
;;           | the type "CulDeSackError" is signaled.
;;           |---------------------------------------------------------
;;           | If a nimiety of tracks governs the motation
;;           | contingencies, thus inflicting the anabasis with a state
;;           | of ambiguity, an error of the type "AmbiguousTrackError"
;;           | is signaled.
;;   ==================================================================
;;   DATA CASTALDY
;;   ------------------------------------------------------------------
;;   $       | Purges the buffer.
;;   ..................................................................
;;   0       | Appends the character "0" to the buffer's rear.
;;   ..................................................................
;;   1       | Appends the character "1" to the buffer's rear.
;;   ..................................................................
;;   2       | Appends the character "2" to the buffer's rear.
;;   ..................................................................
;;   3       | Appends the character "3" to the buffer's rear.
;;   ..................................................................
;;   4       | Appends the character "4" to the buffer's rear.
;;   ..................................................................
;;   5       | Appends the character "5" to the buffer's rear.
;;   ..................................................................
;;   6       | Appends the character "6" to the buffer's rear.
;;   ..................................................................
;;   7       | Appends the character "7" to the buffer's rear.
;;   ..................................................................
;;   8       | Appends the character "8" to the buffer's rear.
;;   ..................................................................
;;   9       | Appends the character "9" to the buffer's rear.
;;   ==================================================================
;;   INPUT/OUTPUT INTERCOURSE
;;   ------------------------------------------------------------------
;;   :       | Prints the buffer content in its ipsissima verba
;;           | constitution to the standard output conduit.
;;   ..................................................................
;;   .       | Prints the character whose ASCII code concurs with the
;;           | buffer's value, when construed as an integer number, to
;;           | the standard output conduit.
;;   ..................................................................
;;   ;       | Queries the standard input conduit for a line and
;;           | the thus obtained character sequence to the buffer.
;;   ------------------------------------------------------------------
;; 
;; 
;; Implementation
;; ==============
;; This interpreter's implementation constitutes an effort exercised in
;; the programming language Common Lisp, its operation a champarty of
;; two tiers: Imprimis, a reformulation of the one-dimensional
;; Pathfollow source code string is adhibited in order to realize a
;; veridicous two-dimensional plasmature.
;; 
;; Ensuing from this fingent parasceve, the actual execution tier's
;; invocation is accommodated, pursuing the imposed went.
;; 
;; --------------------------------------------------------------------
;; 
;; Author: Kaveh Yousefi
;; Date:   2026-07-18
;; 
;; Sources:
;;   [esolang:2026:Pathfollow]
;;   The Esolang contributors, "User:AnotherUser05/Archive/Pathfollow",
;;     June 17th, 2026
;;   URL: "https://esolangs.org/wiki/User:AnotherUser05/Archive/
;;         Pathfollow"
;; 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the type operations.                       -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro define-a-predicated-type
    (type-name (candidate-name &rest lambda-list)
     &body body)
  "Defines a derived type, the agnomination of whom accompts for the
   TYPE-NAME's ipsissima verba dation, the formal parameters remaining
   an appropriation of the LAMBDA-LIST, and whose docimasy's subject
   entertains its accessibility via the CANDIDATE-NAME; evaluates the
   BODY forms, and construes the desinent form's primary return value
   as the perquisition's conclusion, with a \"generalized boolean\"
   value of \"true\" being considered paregal to the fathomed object's
   compatibility with the thus imposed antecedent, while a \"false\"
   response shall serve as its refutation.
   ---
   The first BODY form, upon its evaluation to a string, will be
   imputed to contribute the type definition's documentation string,
   and, as a corollary, will be reappropriated for this purpose."
  (let ((predicate-name (gensym)))
    (declare (type symbol predicate-name))
    `(deftype ,type-name ,lambda-list
       ,(or
          (and
            (stringp (first body))
            (pop body))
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

(define-a-predicated-type list-of
    (candidate
     &optional (element-type '*))
  "The ``list-of'' type defines a linked list the componency of whom
   derives from an arbitrary mountenance of members, everichon among
   these an adherent to the ELEMENT-TYPE, for thilk the default
   configuration assumes the generic sentinel ``*''."
  (and
    (listp candidate)
    (loop
      for    probed-element of-type T in (the list candidate)
      always (typep probed-element element-type))))

;;; -------------------------------------------------------

(define-a-predicated-type hash-table-of
    (candidate
     &optional (key-type '*) (value-type '*))
  "The ``hash-table-of'' type defines a hash table the componency of
   whom is edified upon an arbitrary mountenance of entries, each such
   a jumelle of a key compliant with the KEY-TYPE and an affiliated
   value subsuming into the VALUE-TYPE, for both constituents imposes
   the generic sentinel ``*'' the default configuration."
  (and
    (hash-table-p candidate)
    (loop
      for probed-key
        of-type T
        being the hash-keys in (the hash-table candidate)
      using
        (hash-value probed-value)
      always
        (and
          (typep probed-key   key-type)
          (typep probed-value value-type)))))

;;; -------------------------------------------------------

(deftype point ()
  "The ``point'' type defines a location in the two-dimensional
   Cartesian space of integral partage, the vehicle of its ponibility
   either a complex number compact of a twissel of ``fixnum''
   components, or a scalar ``fixnum'', the diorisms of whom bifurcate
   into the following:
     ------------------------------------------------------------------
     Concrete type    | Conformation | Interpretation
     -----------------+--------------+---------------------------------
     (complex fixnum) | (x, y)       | A point composed of the x- and
                      |              | y-coordinates.
     ..................................................................
     fixnum           | (x, 0)       | A point composed of an arbitrary
                      |              | x-coordinate and a stringently
                      |              | zero-valued y-moiety.
     ------------------------------------------------------------------"
  '(or fixnum (complex fixnum)))

;;; -------------------------------------------------------

(deftype direction ()
  "The ``direction'' type enumerates the directions admissible for the
   program flow's peragrations inwith a Pathfollow program."
  '(member :none :left :right :up :down))

;;; -------------------------------------------------------

(deftype grid ()
  "The ``grid'' type defines a sparse two-dimensional reticulation of
   characters in terms of a hash table, the keys of which represent the
   coordinates by ``point'' objects, alligated into an affiliation with
   character values."
  '(hash-table-of point character))

;;; -------------------------------------------------------

(deftype unsigned-integer ()
  "The ``unsigned-integer'' type defines an integral number whose lower
   bourne is imposed as the inclusive zero (0) value, but thilk wists
   of no impediment anent the obverse moutenance."
  '(integer 0 *))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the bespoke condition types.               -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-condition Pathfollow-Error (simple-error)
  ()
  (:documentation
    "The ``Pathfollow-Error'' condition type applies itself to a common
     firmament's dation entreparted by all conditions in their pursuit
     of an anomalous circumstance's representation during any of a
     Pathfollow program's stages."))

;;; -------------------------------------------------------

(define-condition Ambiguous-Track-Error (Pathfollow-Error)
  ()
  (:documentation
    "The ``Ambiguous-Track-Error'' condition type serves in a
     plasmature's vouchsafement appertaining to anomalies whose gendrure
     ensues from a nimiety of possible tracks for a further anabasis."))

;;; -------------------------------------------------------

(define-condition Cul-de-Sack-Error (Pathfollow-Error)
  ()
  (:documentation
    "The ``Cul-de-Sack-Error'' condition type serves in a plasmature's
     vouchsafement appertaining to anomalies whose gendrure
     ensues from a carency of tracks for a further anabasis."))

;;; -------------------------------------------------------

(define-condition IP-Out-Of-Bounds-Error (Pathfollow-Error)
  ()
  (:documentation
    "The ``IP-Out-of-Bounds-Error'' condition type serves in a
     plasmature's vouchsafement appertaining to anomalies whose gendrure
     ensues the program instruction pointer's (IP) transgression of a
     Pathfollow code grid's admissible bournes."))

;;; -------------------------------------------------------

(defun signal-an-ambiguous-track-error (format-control
                                        &rest format-arguments)
  "Signals an error of the type ``Ambiguous-Track-Error'', its
   apprizal's message constituting an assemblage from the FORMAT-CONTROL
   operating in a champarty with the FORMAT-ARGUMENTS."
  (declare (type simple-string format-control))
  (declare (type (list-of T)   format-arguments))
  (error 'Ambiguous-Track-Error
    :format-control   format-control
    :format-arguments format-arguments))

;;; -------------------------------------------------------

(defun signal-a-cul-de-sack-error (format-control
                                   &rest format-arguments)
  "Signals an error of the type ``Cul-de-Sack-Error'', its apprizal's
   message constituting an assemblage from the FORMAT-CONTROL operating
   in a champarty with the FORMAT-ARGUMENTS."
  (declare (type simple-string format-control))
  (declare (type (list-of T)   format-arguments))
  (error 'Cul-de-Sack-Error
    :format-control   format-control
    :format-arguments format-arguments))

;;; -------------------------------------------------------

(defun signal-an-ip-out-of-bounds-error (ip-x
                                         ip-y
                                         grid-width
                                         grid-height)
  "Signals an error of the type ``IP-Out-Of-Bounds-Error'', its
   apprizal's message incorporating the instruction pointer position
   (IP-X, IP-Y) in the context of a grid composed of the GRID-WIDTH
   number of columns and the GRID-HEIGHT tally of rows."
  (declare (type fixnum ip-x))
  (declare (type fixnum ip-y))
  (declare (type fixnum grid-width))
  (declare (type fixnum grid-height))
  (error 'IP-Out-Of-Bounds-Error
    :format-control
      "The instruction pointer (IP), empight on the position (~d, ~d) ~
       has transgressed the admissible program grid bournes impounded ~
       by a column index in [0, ~d] and a row index in [0, ~d]."
    :format-arguments
      (list ip-x ip-y (1- grid-width) (1- grid-height))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the branching classes.                     -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defstruct (Branch
  (:constructor build-a-branch
    (direction
     is-directed-p))
  (:constructor build-an-undirected-branch
    (direction
     &aux (is-directed-p NIL)))
  (:constructor build-a-directed-branch
    (direction
     &aux (is-directed-p T))))
  "The ``Branch'' class vouchsafes a compendious plasmature to a track
   decurring from a particular point, its dioristic composition a twain
   of the branch's direction and a Boolean discriminant concerning its
   progression along one or both airts."
  (direction     (error "No direction has been specified.")
                 :type      direction
                 :read-only T)
  (is-directed-p (error "No directed flag has been specified.")
                 :type      boolean
                 :read-only T))

;;; -------------------------------------------------------

(defstruct (Guarded-Branch
  (:include     Branch)
  (:constructor build-a-guarded-branch
    (branch
     end-position
     &aux (direction     (branch-direction     branch))
          (is-directed-p (branch-is-directed-p branch)))))
  "The ``Guarded-Branch'' class applies itself to the dation of a
   specialized species of a route's branch with whom an adscititious
   participant in the form of an antecedent, molded in an unsigned
   integer number's guise, is allied, and which lays its amplection
   both around a foundational and already extant ``Branch'' and the
   two-dimensional position of the last digit partaking of the guard's
   occupied tmema in the Pathfollow program grid."
  (branch       (error "No branch has been supplied.")
                :type      Branch
                :read-only T)
  (end-position (error "No end position has been supplied.")
                :type      point
                :read-only T))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Declaration of the logical operations.                       -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun convert-into-a-boolean-value (object)
  "Construes the OBJECT in its agency as a \"generalized boolean\" and
   returns a veridicous Boolean tantamount, returning for a non-``NIL''
   input a ``boolean'' value of ``T''; otherwise, for a ``NIL'' OBJECT,
   responds with ``NIL'' itself."
  (declare (type T object))
  (the boolean
    (not (null object))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the character operations.                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type standard-char +SPACE-CHARACTER+))

;;; -------------------------------------------------------

(defparameter +SPACE-CHARACTER+
  (code-char 32)
  "Represents the space character, affiliated with the ASCII code 32,
   in a portable manner.")

;;; -------------------------------------------------------

(defun newline-character-p (candidate)
  "Determines whether the CANDIDATE represents a newline character,
   returning on confirmation a ``boolean'' value of ``T'', otherwise
   ``NIL''."
  (declare (type character candidate))
  (the boolean
    (convert-into-a-boolean-value
      (<= 10 (char-code candidate) 13))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the string operations.                     -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun convert-into-a-simple-base-string (source)
  "Converts the SOURCE string into a simple base string, either
   returning a fresh ``simple-base-string'' object based upon the
   input's content, upon thilk's carency in compatibility with the
   specialized type; or, if already subsuming into the optated species,
   delivers the SOURCE itself."
  (declare (type string source))
  (the simple-base-string
    (coerce source 'simple-base-string)))

;;; -------------------------------------------------------

(defun convert-into-a-simple-string (source)
  "Converts the SOURCE string into a simple string, either returning a
   fresh ``simple-string'' object based upon the input's content, upon
   thilk's carency in compatibility with the specialized type; or, if
   already subsuming into the optated species, delivers the SOURCE
   itself."
  (declare (type string source))
  (the simple-string
    (coerce source 'simple-string)))

;;; -------------------------------------------------------

(defun format-into-a-simple-string (control-string
                                    &rest format-arguments)
  "Creates and returns a fresh simple string by formatting the
   CONTROL-STRING by adminiculum of the FORMAT-ARGUMENTS, proceeding in
   the ejusdem generis rut of the autochthonous Common Lisp function
   ``format''."
  (declare (type string      control-string))
  (declare (type (list-of T) format-arguments))
  (the simple-string
    (convert-into-a-simple-string
      (apply #'format NIL control-string format-arguments))))

;;; -------------------------------------------------------

(defun concatenate-the-lines (&rest lines)
  "Concatenates the LINES into a single string by alligating each two
   attiguous lines with one newline imell, and returns a fresh simple
   string comprehending the result."
  (declare (type (list-of string) lines))
  (the simple-string
    (format-into-a-simple-string "~{~a~^~%~}" lines)))

;;; -------------------------------------------------------

(defun null-string-p (source)
  "Determines whether the SOURCE represents the null string, that is,
   an empty string, returning on confirmation a ``boolean'' value of
   ``T'', otherwise ``NIL''."
  (declare (type simple-string source))
  (the boolean
    (convert-into-a-boolean-value
      (zerop
        (length source)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the point operations.                      -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun specify-a-point (x y)
  "Creates and returns a fresh ``point'' whose coordinates are desumed
   from the horizontal X- and the vertical Y-specification."
  (declare (type fixnum x))
  (declare (type fixnum y))
  (the point
    (complex x y)))

;;; -------------------------------------------------------

(defun point-x (point)
  "Returns the POINT's x-coordinate."
  (declare (type point point))
  (the fixnum
    (realpart point)))

;;; -------------------------------------------------------

(defun point-y (point)
  "Returns the POINT's y-coordinate."
  (declare (type point point))
  (the fixnum
    (imagpart point)))

;;; -------------------------------------------------------

(defmacro destructure-the-point ((x-variable y-variable) point
                                 &body body)
  "Evaluates the POINT, binds its x-coordinate to the X-VARIABLE and
   its y-coordinate to the Y-VARIABLE, executes the BODY forms, and
   returns the desinent form's results."
  (let ((evaluated-point (gensym)))
    (declare (type symbol evaluated-point))
    `(let ((,evaluated-point ,point))
       (declare (type point ,evaluated-point))
       (declare (ignorable  ,evaluated-point))
       (let ((,x-variable (point-x ,evaluated-point))
             (,y-variable (point-y ,evaluated-point)))
         (declare (type fixnum ,x-variable))
         (declare (ignorable   ,x-variable))
         (declare (type fixnum ,y-variable))
         (declare (ignorable   ,y-variable))
         ,@body))))

;;; -------------------------------------------------------

(defun locate-the-next-point-in (start-point direction
                                 &optional (distance 1))
  "Returns the coordinates obtained by a translation from the
   START-POINT along the DIRECTION by the DISTANCE."
  (declare (type point     start-point))
  (declare (type direction direction))
  (declare (type fixnum    distance))
  (the point
    (destructure-the-point (start-x start-y) start-point
      (case direction
        (:left
          (specify-a-point (- start-x distance)    start-y))
        (:right
          (specify-a-point (+ start-x distance)    start-y))
        (:up
          (specify-a-point    start-x           (- start-y distance)))
        (:down
          (specify-a-point    start-x           (+ start-y distance)))
        (otherwise
          (error "No point exists in the direction ~s." direction))))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the directional operations.                -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun directions-are-orthogonal-p (first-direction second-direction)
  "Determines whether the FIRST-DIRECTION and the SECOND-DIRECTION
   establish a relationship of orthogonality, returning on confirmation
   a ``boolean'' value of ``T'', otherwise ``NIL''."
  (declare (type direction first-direction))
  (declare (type direction second-direction))
  (the boolean
    (convert-into-a-boolean-value
      (case first-direction
        ((:left :right)
          (or (eq second-direction :up)
              (eq second-direction :down)))
        ((:up :down)
          (or (eq second-direction :right)
              (eq second-direction :left)))
        (otherwise
          (error "The direction ~s constitutes an unexpected value."
            first-direction))))))

;;; -------------------------------------------------------

(defun directions-are-obverse-p (first-direction second-direction)
  "Determines whether the FIRST-DIRECTION and the SECOND-DIRECTION point
   into exactly athwart airts, returning on confirmation a ``boolean''
   value of ``T'', otherwise ``NIL''."
  (declare (type direction first-direction))
  (declare (type direction second-direction))
  (the boolean
    (convert-into-a-boolean-value
      (or (and (eq first-direction  :left)
               (eq second-direction :right))
          (and (eq first-direction  :right)
               (eq second-direction :left))
          (and (eq first-direction  :up)
               (eq second-direction :down))
          (and (eq first-direction  :down)
               (eq second-direction :up))))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Declaration of the grid variables and constants.             -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type grid   *grid*))
(declaim (type fixnum *grid-width*))
(declaim (type fixnum *grid-height*))
(declaim (type point  *start-point*))

;;; -------------------------------------------------------

(defparameter *grid*
  (make-hash-table :test #'eql)
  "The Pathfollow program to execute molded into a veridicous
   two-dimensional Cartesian plasmature through a sparse array's
   adminiculum.")

(defparameter *grid-width*
  0
  "The accompt of columns comprising the program ``*GRID*''.")

(defparameter *grid-height*
  0
  "The accompt of rows comprising the program ``*GRID*''.")

(defparameter *start-point*
  (specify-a-point 0 0)
  "The two-dimensional position of the program start point symbol \"@\"
   in the ``*GRID*''.")



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the grid operations.                       -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun grid-symbol-at (position)
  "Returns the symbol empight at the POSITION into the program
   ``*GRID*''; or, upon a carency in its definition, responds with the
   space character."
  (declare (type point position))
  (the character
    (gethash position *grid* +SPACE-CHARACTER+)))

;;; -------------------------------------------------------

(defun (setf grid-symbol-at) (new-symbol position)
  "Stores the NEW-SYMBOL in the ``*GRID*'' cell amenable to the
   POSITION and returns no value."
  (declare (type character new-symbol))
  (declare (type point     position))
  (setf (gethash position *grid* +SPACE-CHARACTER+) new-symbol)
  (values))

;;; -------------------------------------------------------

(defun grid-symbol-at-xy (x y)
  "Returns the symbol empight at the point whose ponibility is
   accommodated by the coordinate jumelle (X, Y) into the program
   ``*GRID*''; or, upon a carency in its definition, responds with the
   space character.
   ---
   This operation's participation limns an amenity's vouchsafement in
   an alternative to the ``grid-symbol-at'' function, the optated
   location being capacitated to occur in its separate coordinates."
  (declare (type fixnum x))
  (declare (type fixnum y))
  (the character
    (grid-symbol-at
      (specify-a-point x y))))

;;; -------------------------------------------------------

(defun (setf grid-symbol-at-xy) (new-symbol x y)
  "Stores the NEW-SYMBOL in the ``*GRID*'' cell located at the point
   whose ponibility ensues from the coordinates jumelle (X, Y) and
   returns no value.
   ---
   This operation's participation limns an amenity's vouchsafement in
   an alternative to the ``grid-symbol-at'' function, the optated
   location being capacitated to occur in its separate coordinates."
  (declare (type character new-symbol))
  (declare (type fixnum    x))
  (declare (type fixnum    y))
  (setf (grid-symbol-at (specify-a-point x y)) new-symbol)
  (values))

;;; -------------------------------------------------------

(defun grid-symbol-at-equals-p (position desideratum)
  "Determines whether the symbol empight at the POSITION in the
   ``*GRID*'' equals the DESIDERATUM, returning on confirmation a
   ``boolean'' value of ``T'', otherwise ``NIL''."
  (declare (type point     position))
  (declare (type character desideratum))
  (the boolean
    (convert-into-a-boolean-value
      (char= (grid-symbol-at position) desideratum))))

;;; -------------------------------------------------------

(defun start-point-exists-at-p (position)
  "Determines whether the symbol empight at the POSITION in the
   ``*GRID*'' represents the program start point character \"@\",
   returning on confirmation a ``boolean'' value of ``T'', otherwise
   ``NIL''."
  (declare (type point position))
  (the boolean
    (grid-symbol-at-equals-p position #\@)))

;;; -------------------------------------------------------

(defun load-the-program-into-the-grid (source)
  "Transfers the piece of Pathfollow SOURCE code into the ``*GRID*'',
   concomitantly vouchsafing a veridicous two-dimensional plasmature
   upon the same, and returns no value."
  (declare (type simple-string source))
  (clrhash *grid*)
  (if (null-string-p source)
    (psetf
      *grid-width*  0
      *grid-height* 0)
    (loop
      initially
        (psetf
          *grid-width*  1
          *grid-height* 1)
      
      with x              of-type fixnum    = 0
      and  y              of-type fixnum    = 0
      
      for  current-symbol of-type character across source
      
      if (newline-character-p current-symbol) do
        (setf x             0)
        (incf y             1)
        (incf *grid-height* 1)
      else do
        (setf (grid-symbol-at-xy x y) current-symbol)
        (incf x 1)
        (setf *grid-width* (max *grid-width* x))
      end))
  (values))

;;; -------------------------------------------------------

(defun print-the-grid ()
  "Prints the ``*GRID*'' in a human-readable plasmature to the standard
   output conduit and returns no value."
  (format *query-io*
    "~&The grid contains ~d columns and ~d rows:"
    *grid-width* *grid-height*)
  (loop for y of-type fixnum from 0 below *grid-height* do
    (format *query-io* "~%")
    (loop for x of-type fixnum from 0 below *grid-width* do
      (format *query-io* "~c"
        (grid-symbol-at-xy x y))))
  (values))

;;; -------------------------------------------------------

(defun search-for-the-program-start-points ()
  "Locates all ``*GRID*'' cells comprehending the program start symbol
   \"@\" and returns two values:
     (1) The non-negative tally of the detected start points.
     (2) The coordinates of the detected start points in a list of
         ``point'' instances, ordered in a row-major fashion commencing
         from the upper left ``*GRID*'' corner and dispanding in a
         dextral and downward airts towards the lower right desinence."
  (the (values fixnum (list-of point))
    (loop
      with number-of-start-points
        of-type fixnum
        =       0
      for y
        of-type fixnum
        from    0
        below   *grid-height*
      append
        (loop
          for x
            of-type fixnum
            from    0
            below   *grid-width*
          for current-position
            of-type point
            =       (specify-a-point x y)
          when (start-point-exists-at-p current-position)
            do  (incf number-of-start-points)
            and collect current-position
              into    start-points-in-current-row
              of-type list
          end
          finally
            (return start-points-in-current-row))
        into all-start-points of-type list
      finally
        (return
          (values number-of-start-points all-start-points)))))

;;; -------------------------------------------------------

(defun locate-the-program-start-point ()
  "Locates the coordinates of the program start symbol \"@\" in the
   ``*SOURCE*'', stores thilk in the global ``*START-POINT*'' variable,
   and returns no value."
  (multiple-value-bind (number-of-start-points start-points)
      (search-for-the-program-start-points)
    (declare (type fixnum          number-of-start-points))
    (declare (type (list-of point) start-points))
    (cond
      ((zerop number-of-start-points)
        (error "No start point could be detected."))
      ((> number-of-start-points 1)
        (error
          "Too many start points (~d) have been detected: ~a."
          number-of-start-points
          start-points))
      (T
        (setf *start-point*
          (first start-points)))))
  (values))

;;; -------------------------------------------------------

(defun valid-grid-position-p (point)
  "Determines whether the POINT represents a valid location into the
   Pathfollow program ``*GRID*'', returning on confirmation a
   ``boolean'' value of ``T'', otherwise ``NIL''."
  (declare (type point point))
  (the boolean
    (destructure-the-point (x y) point
      (convert-into-a-boolean-value
        (and
          (<= 0 x (1- *grid-width*))
          (<= 0 y (1- *grid-height*)))))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the data buffer ("value").                 -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type string *buffer*))

;;; -------------------------------------------------------

(defparameter *buffer*
  (make-array 0 :element-type 'character :adjustable T :fill-pointer T)
  "The Pathfollow \"value\" manifested in a dynamic string.")

;;; -------------------------------------------------------

(defgeneric append-to-the-buffer (new-content)
  (:documentation
    "Appends the NEW-CONTENT to the ``*BUFFER*'' and returns no value.")
  
  (:method ((new-content character))
    (declare (type character new-content))
    (vector-push-extend new-content *buffer*)
    (values))
  
  (:method ((new-content T))
    (declare (type T new-content))
    (format *buffer* "~a" new-content)
    (values)))

;;; -------------------------------------------------------

(defun print-the-buffer-as-a-number ()
  "Prints the ``*BUFFER*''' content in its verbatim numeric form to the
   standard output conduit and returns no value."
  (format       *query-io* "~a" *buffer*)
  (force-output *query-io*)
  (values))

;;; -------------------------------------------------------

(defun print-the-buffer-as-a-character ()
  "Prints the ``*BUFFER*''' content to the standard output conduit and
   returns no value."
  (format *query-io* "~c"
    (code-char
      (parse-integer *buffer*)))
  (force-output *query-io*)
  (values))

;;; -------------------------------------------------------

(defun buffer-value-equals-p (guard)
  "Determines whether the ``*BUFFER*'' content equals the GUARD,
   returning on confirmation a ``boolean'' value of ``T'', otherwise
   ``NIL''."
  (declare (type unsigned-integer guard))
  (the boolean
    (let ((numeric-buffer-value
            (ignore-errors
              (parse-integer *buffer*))))
      (declare (type (or null integer) numeric-buffer-value))
      (convert-into-a-boolean-value
        (and
          numeric-buffer-value
          (= numeric-buffer-value guard))))))

;;; -------------------------------------------------------

(defun purge-the-buffer ()
  "Purges the ``*BUFFER*'' enkerly and returns no value."
  (setf (fill-pointer *buffer*) 0)
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the interpreter variables and constants.   -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type point     *ip-position*))
(declaim (type fixnum    *ip-position-x*))
(declaim (type fixnum    *ip-position-y*))
(declaim (type direction *ip-direction*))
(declaim (type character *current-symbol*))
(declaim (type boolean   *program-has-halted-p*))

;;; -------------------------------------------------------

(defparameter *ip-position*
  (specify-a-point 0 0)
  "The current position into the program ``*GRID*'' as a tuple of x-
   and y-coordinates.")

(define-symbol-macro *ip-position-x*
  (the fixnum
    (point-x *ip-position*)))

(define-symbol-macro *ip-position-y*
  (the fixnum
    (point-y *ip-position*)))

(defparameter *ip-direction*
  :none
  "The currently assumed peragration direction.")

(define-symbol-macro *current-symbol*
  (the character
    (grid-symbol-at *ip-position*)))

(defparameter *program-has-halted-p*
  NIL
  "A Boolean flag which determines whether the Pathfollow program has
   been halted by adminiculum of the \"x\" instruction.")

;;; -------------------------------------------------------

(defun validate-the-ip-position ()
  "Determines whether the instruction pointer (IP) is empight on a
   valid position into the program ``*GRID*'', returning on confirmation
   no value; otherwise signals an error of the type
   ``IP-Out-Of-Bounds-Error''."
  (unless (valid-grid-position-p *ip-position*)
    (signal-an-ip-out-of-bounds-error
      *ip-position-x*
      *ip-position-y*
      *grid-width*
      *grid-height*))
  (values))

;;; -------------------------------------------------------

(defun move-to-the-program-start-point ()
  "Relocates the instruction pointer (IP) to the program's start point
   and returns no value."
  (setf *ip-position* *start-point*)
  (values))

;;; -------------------------------------------------------

(defun advance-to-the-next-symbol ()
  "Translates the instruction pointer (IP) one step into the currently
   configured airt and returns no value."
  (setf *ip-position*
    (locate-the-next-point-in *ip-position* *ip-direction* 1))
  (validate-the-ip-position)
  (values))

;;; -------------------------------------------------------

(defgeneric align-the-ip-with-the-branch (branch)
  (:documentation
    "Aligns the instruction pointer's (IP) position and direction with
     the BRANCH's dioristic configurations and returns no value.")
  
  (:method ((branch Branch))
    "Retains the instruction pointer (IP) position, while modulating
     its orientation to align with the BRANCH's direction and returns
     no value."
    (declare (type Branch branch))
    (setf *ip-direction*
      (branch-direction branch))
    (values))
  
  (:method ((branch Guarded-Branch))
    "Empights the instruction pointer (IP) at the position immediately
     succeeding the guarded BRANCH's desinent guard digit, while
     concomitantly appropriating the respective direction, and returns
     no value."
    (declare (type Guarded-Branch branch))
    (psetf
      *ip-position*
        (guarded-branch-end-position branch)
      *ip-direction*
        (guarded-branch-direction branch))
    (values)))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the general branch detectors.              -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun find-the-points-in-the-visne ()
  "Returns the positions circumambient to the instruction pointer (IP)
   as four values:
     (1) The point immediately above    the instruction pointer.
     (2) The point immediately right of the instruction pointer.
     (3) The point immediately alow     the instruction pointer.
     (4) The point immediately left of  the instruction pointer."
  (the (values point point point point)
    (values
      (locate-the-next-point-in *ip-position* :up)
      (locate-the-next-point-in *ip-position* :right)
      (locate-the-next-point-in *ip-position* :down)
      (locate-the-next-point-in *ip-position* :left))))

;;; -------------------------------------------------------

(defun collect-the-accolent-symbols ()
  "Returns the ``*GRID*'' symbols circumambient to the instruction
   pointer (IP) as four values:
     (1) The symbol stored in the cell immediately aboon the instruction
         pointer.
     (2) The symbol stored in the cell immediately right of the
         instruction pointer.
     (3) The symbol stored in the cell immediately alow the instruction
         pointer.
     (4) The symbol stored in the cell immediately left of the
         instruction pointer."
  (the (values character character character character)
    (multiple-value-bind
        (point-above point-right-of point-below point-left-of)
        (find-the-points-in-the-visne)
      (declare (type point point-above))
      (declare (type point point-right-of))
      (declare (type point point-below))
      (declare (type point point-left-of))
      (values
        (grid-symbol-at point-above)
        (grid-symbol-at point-right-of)
        (grid-symbol-at point-below)
        (grid-symbol-at point-left-of)))))

;;; -------------------------------------------------------

(defun collect-the-branches ()
  "Returns a fresh list comprehending the outgoing tracks in the
   instruction pointer's (IP) circumjacency as ``Branch'' instances."
  (the (list-of Branch)
    (multiple-value-bind
        (symbol-above dextral-symbol symbol-below sinistral-symbol)
        (collect-the-accolent-symbols)
      (declare (type character symbol-above))
      (declare (type character dextral-symbol))
      (declare (type character symbol-below))
      (declare (type character sinistral-symbol))
      (let ((branches NIL))
        (declare (type (list-of T) branches))
        (case symbol-above
          (#\|
            (push (build-an-undirected-branch :up) branches))
          (#\^
            (push (build-a-directed-branch :up) branches))
          (otherwise
            NIL))
        (case dextral-symbol
          (#\-
            (push (build-an-undirected-branch :right) branches))
          (#\>
            (push (build-a-directed-branch :right) branches))
          (otherwise
            NIL))
        (case symbol-below
          (#\|
            (push (build-an-undirected-branch :down) branches))
          (#\v
            (push (build-a-directed-branch :down) branches))
          (otherwise
            NIL))
        (case sinistral-symbol
          (#\-
            (push (build-an-undirected-branch :left) branches))
          (#\<
            (push (build-a-directed-branch :left) branches))
          (otherwise
            NIL))
        (nreverse branches)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the start point navigation operation.      -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun determine-the-initial-ip-direction ()
  "Determines the incipial program flow direction, configures the
   ``*IP-DIRECTION*'' variable to thilk, and returns no value."
  (let ((branches (collect-the-branches)))
    (declare (type (list-of Branch) branches))
    (cond
      ;; No outgoing track found?
      ((null branches)
        (signal-a-cul-de-sack-error
          "No track decurs from the start point at the ~
           position (~d, ~d)."
          *ip-position-x*
          *ip-position-y*))
      ;; More than one outgoing track found?
      ((rest branches)
        (signal-an-ambiguous-track-error
          "More than one track decurs from the start point at the ~
           position (~d, ~d)."
          *ip-position-x*
          *ip-position-y*))
      ;; Exactly one outgoing track found?
      (T
        (align-the-ip-with-the-branch
          (first branches)))))
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the guarded branch detectors.              -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun parse-the-directed-integer-string (source direction)
  "Parses the SOURCE string, the same ensconces an unsigned integer
   number's digits, their ordonnance a dependent upon the collating
   DIRECTION, and, if comprehending one or more decimal digits, returns
   the thus obtained numeric value; otherwise, for an empty SOURCE
   string, responds with the ``NIL'' sentinel."
  (declare (type string    source))
  (declare (type direction direction))
  (the (or null unsigned-integer)
    (nth-value 0
      (ignore-errors
        (parse-integer
          (if (or (eq direction :left) (eq direction :up))
            (reverse source)
            source))))))

;;; -------------------------------------------------------

(defun collect-the-digits-in-the-direction (start-position direction)
  "Proceeding from the START-POSITION into the ``*GRID*'' and avaunting
   along the imposed DIRECTION, collects all attiguous decimal digits
   thus encountered and returns two values:
     (1) A fresh string comprehending the zero or more gleaned decimal
         digits.
     (2) The coordinates in the board of the desinent obtained digit;
         or, if no digit could be located, the START-POSITION itself."
  (declare (type point     start-position))
  (declare (type direction direction))
  (the (values string point)
    (with-open-stream (digits (make-string-output-stream))
      (declare (type string-stream digits))
      (loop
        for prevenient-position
          of-type point
          =       start-position
          then    current-position
        for current-position
          of-type point
          =       start-position
          then    (locate-the-next-point-in
                    current-position
                    direction)
        for current-symbol
          of-type character
          =       (grid-symbol-at current-position)
        
        while (digit-char-p current-symbol) do
          (write-char current-symbol digits)
        
        finally
          (return
            (values
              (get-output-stream-string digits)
              prevenient-position))))))

;;; -------------------------------------------------------

(defun parse-the-number-in-the-direction (start-position direction)
  "Proceeding from the START-POSITION into the ``*GRID*'' and avaunting
   along the imposed DIRECTION, attents to parse an unsigned integer
   number whose componency is edified upon one or more decimal digits,
   and returns two values:
     (1) If an integer number could be parsed, its numeric value;
         otherwise the ``NIL'' sentinel.
     (2) If an integer number could be parsed, the coordinates of the
         point entailing the desinent digit; otherwise the
         START-POSITION itself."
  (declare (type point     start-position))
  (declare (type direction direction))
  (the (values (or null unsigned-integer) point)
    (multiple-value-bind (digits new-position)
        (collect-the-digits-in-the-direction start-position direction)
      (declare (type string digits))
      (declare (type point  new-position))
      (values
        (parse-the-directed-integer-string digits direction)
        new-position))))

;;; -------------------------------------------------------

(defun probe-for-a-guarded-branch (branch start-position)
  "Determines whether BRANCH represents a directed specimen affiliated
   with an integral number as its guard, the docimasy's inchoation
   commencing at the inclusive START-POSITION, and returns two values:
     (1) If the BRANCH constitutes a directed track and concomitantly
         ligates with an integral guard, a ``boolean'' value of ``T'',
         otherwise ``NIL''.
     (2) If the BRANCH constitutes a directed track and concomitantly
         ligates with an integral guard, the position of the guard's
         desinent digit in the ``*GRID*''; otherwise the START-POSITION
         itself."
  (declare (type Branch  branch))
  (declare (type point   start-position))
  (the (values boolean point)
    (multiple-value-bind (guard end-position)
        (parse-the-number-in-the-direction
          start-position
          (branch-direction branch))
      (declare (type (or null unsigned-integer) guard))
      (declare (type point                      end-position))
      (values
        (and guard (buffer-value-equals-p guard))
        end-position))))

;;; -------------------------------------------------------

(defun extract-the-eligible-guarded-branches (branches)
  "Returns a fresh list comprehending only those members of the BRANCHES
   which partake of a simulataneous undirected nature and a concurrence
   of the appertaining integral guard with the current buffer content."
  (declare (type (list-of Branch) branches))
  (the (list-of Guarded-Branch)
    (loop
      with branch-is-eligible-p
        of-type boolean
        =       NIL
      and  end-position
        of-type point
        =       (specify-a-point 0 0)
      
      for probed-branch
        of-type Branch
        in      branches
      
      if (branch-is-directed-p probed-branch) do
        (multiple-value-setq (branch-is-eligible-p end-position)
          (probe-for-a-guarded-branch probed-branch
            (locate-the-next-point-in *ip-position*
              (branch-direction probed-branch)
              2)))
      else do
        (setf branch-is-eligible-p NIL)
      end
      
      when branch-is-eligible-p
        collect (build-a-guarded-branch probed-branch end-position)
      end)))

;;; -------------------------------------------------------

(defun extract-the-undirected-branches (branches)
  "Returns a fresh list retaining only those members of the BRANCHES
   which do not partake of a directed nature."
  (declare (type (list-of Branch) branches))
  (the (list-of Branch)
    (remove-if #'branch-is-directed-p branches)))

;;; -------------------------------------------------------

(defun select-a-conditional-branch (branches)
  "Selects and returns from the BRANCHES the most conable specimen."
  (declare (type (list-of Branch) branches))
  (the Branch
    (prog ((eligible-branches NIL))
      (declare (type (list-of Branch) eligible-branches))
      
      (setf eligible-branches
        (extract-the-eligible-guarded-branches branches))
      
      (cond
        ((null eligible-branches)
          (go check-for-undirected-branches))
        ((rest eligible-branches)
          (go too-many-eligible-guarded-branches-found))
        (T
          (go single-eligible-branch-found)))
      
      check-for-undirected-branches
        (setf eligible-branches
          (extract-the-undirected-branches branches))
        (cond
          ((null eligible-branches)
            (go no-branch-found))
          ((rest eligible-branches)
            (go too-many-eligible-undirected-branches-found))
          (T
            (go single-eligible-branch-found)))
      
      no-branch-found
        (signal-a-cul-de-sack-error
          "No eligible branch exists decurring from the conditional ~
           instruction at the position (~d, ~d)."
          *ip-position-x*
          *ip-position-y*)
      
      too-many-eligible-guarded-branches-found
        (signal-an-ambiguous-track-error
          "Too many eligible guarded branches exist decurring from ~
           the conditional instruction at the position (~d, ~d)."
          *ip-position-x*
          *ip-position-y*)
      
      too-many-eligible-undirected-branches-found
        (signal-an-ambiguous-track-error
          "Too many eligible undirected branches exist decurring from ~
           the conditional instruction at the position (~d, ~d)."
          *ip-position-x*
          *ip-position-y*)
      
      single-eligible-branch-found
        (return
          (first eligible-branches)))))

;;; -------------------------------------------------------

(defun traverse-the-randomization-point ()
  "Expected to be empight on a randomization point (\"?\"), aligns the
   instruction pointer (IP) with the most connable branch and returns
   no value."
  (align-the-ip-with-the-branch
    (select-a-conditional-branch
      (collect-the-branches)))
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the turning point navigation operations.   -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun obverse-branch-p (branch)
  "Determines whether the BRANCH perges in an airt obverse to the
   current instruction pointer (IP) direction, returning on confirmation
   a ``boolean'' value of ``T'', otherwise ``NIL''."
  (declare (type Branch branch))
  (the boolean
    (directions-are-obverse-p
      (branch-direction branch)
      *ip-direction*)))

;;; -------------------------------------------------------

(defun remove-the-obverse-branch (branches)
  "Returns a fresh list comprehending the BRANCHES, except for the
   contingent instance perging obverse to the current instruction
   pointer (IP) direction.
   ---
   The BRANCHES list will not be modified."
  (declare (type (list-of Branch) branches))
  (the (list-of Branch)
    (remove-if #'obverse-branch-p branches)))

;;; -------------------------------------------------------

(defun extract-the-eligible-carfax-branches (branches)
  "Extracts from the BRANCHES the subset of covenable membership for a
   Pathfollowing turning instruction's (\"+\") pertuation and returns
   two values:
     (1) A list comprehending the eligible branches with a ponibility
         oriented orthogonal to the current instruction pointer (IP)
         direction.
     (2) A list comprehending the eligible branches not empight in an
         orthogonal airt to the instruction pointer (IP) direction."
  (declare (type (list-of Branch) branches))
  (the (list-of Branch)
    (loop
      for current-branch
        of-type Branch
        in      (remove-the-obverse-branch branches)
      
      if (directions-are-orthogonal-p *ip-direction*
           (branch-direction current-branch))
        collect current-branch into orthogonal-branches
      else
        collect current-branch into straight-branches
      end
      
      finally
        (return
          (values orthogonal-branches straight-branches)))))

;;; -------------------------------------------------------

(defun select-a-turning-branch (branches)
  "Selects and returns from among the BRANCHES the most connable
   specimen in accordance to the turning point instruction's (\"+\")
   diorism.
   ---
   If no eligible branch could be determined, an error of an unspecified
   type is signaled."
  (declare (type (list-of Branch) branches))
  (the Branch
    (multiple-value-bind (orthogonal-branches straight-branches)
        (extract-the-eligible-carfax-branches branches)
      (declare (type (list-of Branch) orthogonal-branches))
      (declare (type (list-of Branch) straight-branches))
      (cond
        ;; No orthogonal branches?
        ;; => Probe for straight avenues.
        ((null orthogonal-branches)
          (cond
            ;; No branches at all?
            ((null straight-branches)
              (signal-a-cul-de-sack-error
                "No eligible branch exists decurring from the turning ~
                 instruction at the position (~d, ~d) while ~
                 peragrating in the direction ~s."
                *ip-position-x*
                *ip-position-y*
                *ip-direction*))
            ;; Too many straight avenues?
            ((rest straight-branches)
              (signal-an-ambiguous-track-error
                "Too many eligible straight branches exist decurring ~
                 from the turning instruction at the position (~d, ~d) ~
                 while peragrating in the direction ~s."
                *ip-position-x*
                *ip-position-y*
                *ip-direction*))
            ;; Exactly one straight avenue?
            (T
              (first straight-branches))))
        ;; Too many orthogonal branches?
        ((rest orthogonal-branches)
          (signal-an-ambiguous-track-error
            "Too many eligible orthogonal branches exist decurring ~
             from the turning instruction at the position (~d, ~d) ~
             while peragrating in the direction ~s."
            *ip-position-x*
            *ip-position-y*
            *ip-direction*))
        ;; Exactly one orthogonal branch?
        (T
          (first orthogonal-branches))))))

;;; -------------------------------------------------------

(defun traverse-the-turning-point ()
  "Expected to be empight on a turning point instruction (\"+\"), aligns
   the instruction pointer (IP) with the most connable branch and
   returns no value."
  (align-the-ip-with-the-branch
    (select-a-turning-branch
      (collect-the-branches)))
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the track peragration operations.          -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type (simple-base-string 6) +TRACK-ELEMENTS+))

;;; -------------------------------------------------------

(defparameter +TRACK-ELEMENTS+
  (convert-into-a-simple-base-string "|-<>^v")
  "Enumerats the symbols representative of track elements in a
   Pathfollow program.")

;;; -------------------------------------------------------

(defun track-element-p (candidate)
  "Determines whether the CANDIDATE partakes of sextuple contingency
   nuncupated to the visualization of track elements, returning on
   confirmation a ``boolean'' value of ``T'', otherwise ``NIL''."
  (declare (type character candidate))
  (the boolean
    (convert-into-a-boolean-value
      (find candidate +TRACK-ELEMENTS+ :test #'char=))))

;;; -------------------------------------------------------

(defun expect-one-of-the-track-symbols (undirected-track-element
                                        directed-track-element)
  "Determines whether the ``*CURRENT-SYMBOL*'' represents any of the
   jumelle of the UNDIRECTED-TRACK-ELEMENT or DIRECT-TRACK-ELEMENT
   characters, on confirmation perging to the next character along the
   instruction pointer's contemporaneous direction, and returning no
   value; otherwise, signals an error of an unspecified type."
  (declare (type character undirected-track-element))
  (declare (type character directed-track-element))
  (if (or (char= *current-symbol* undirected-track-element)
          (char= *current-symbol* directed-track-element))
    (advance-to-the-next-symbol)
    (error
      "The track element \"~c\" or \"~c\" was expected at the ~
       position (~d, ~d), while traversing in the direction ~s, ~
       but instead the symbol \"~c\" has been encountered."
      undirected-track-element
      directed-track-element
      *ip-position-x*
      *ip-position-y*
      *ip-direction*
      *current-symbol*))
  (values))

;;; -------------------------------------------------------

(defun determine-the-valid-track-elements ()
  "Ensuing from the nomothesy under the current instruction pointer
   (IP) direction's imposition, determines the twissel of valid track
   symbols and returns two values:
     (1) The undirected track symbol admissible for the current
         direction.
     (2) The directed track symbol admissible for the current
         direction."
  (the (values standard-char standard-char)
    (case *ip-direction*
      (:up
        (values #\| #\^))
      (:right
        (values #\- #\>))
      (:down
        (values #\| #\v))
      (:left
        (values #\- #\<))
      (otherwise
        (error
          "The direction ~s cannot be assumed by the instruction ~
           pointer."
          *ip-direction*)))))

;;; -------------------------------------------------------

(defun follow-the-current-track ()
  "While the instruction pointer (IP) is empight upon a symbol
   representative of a track visualization, in concord with its
   contemporaneously assigned airt, perges the pointer along this
   direction, finally returning no value."
  (multiple-value-bind (undirected-track-element directed-track-element)
      (determine-the-valid-track-elements)
    (declare (type standard-char undirected-track-element))
    (declare (type standard-char directed-track-element))
    (loop while (track-element-p *current-symbol*) do
      (expect-one-of-the-track-symbols
        undirected-track-element
        directed-track-element)))
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the instruction processors.                -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric evaluate-the-symbol (symbol)
  (:documentation
    "Evaluates the SYMBOL and returns no value."))

;;; -------------------------------------------------------

(defmacro define-a-symbol-evaluator (symbol &body body)
  "Defines a handler concredited with a SYMBOL's processing in the guise
   of a Pathfollow command identifier by furnishment of an
   implementation of the generic method ``evaluate-the-symbol'', the
   aefauld formal parameter of which concredits its agnomination to the
   firmly enstated name ``$symbol'', while concomitantly specializing
   via an ``eql''-conformity on the SYMBOL, the thus produced method's
   body a dation by the BODY forms, the perclose of which segues into
   returning no value.
   ---
   An exemplary invocation is limned in the following:
     (define-a-symbol-evaluator #\x
       (setf *program-has-halted-p* T))"
  `(defmethod evaluate-the-symbol (($symbol (eql ,symbol)))
     (declare (type character $symbol))
     (declare (ignorable      $symbol))
     ,@body
     (values)))

;;; -------------------------------------------------------

(define-a-symbol-evaluator #\$
  (purge-the-buffer)
  (advance-to-the-next-symbol))

;;; -------------------------------------------------------

(define-a-symbol-evaluator #\:
  (print-the-buffer-as-a-number)
  (purge-the-buffer)
  (advance-to-the-next-symbol))

(define-a-symbol-evaluator #\.
  (print-the-buffer-as-a-character)
  (purge-the-buffer)
  (advance-to-the-next-symbol))

(define-a-symbol-evaluator #\;
  (format *query-io* "~&Please enter a line of text: ")
  (force-output)
  (append-to-the-buffer
    (read-line NIL NIL ""))
  (clear-input)
  (advance-to-the-next-symbol))

;;; -------------------------------------------------------

(define-a-symbol-evaluator #\?
  (traverse-the-randomization-point)
  (advance-to-the-next-symbol))

(define-a-symbol-evaluator #\+
  (traverse-the-turning-point)
  (advance-to-the-next-symbol))

;;; -------------------------------------------------------

(define-a-symbol-evaluator #\@
  (advance-to-the-next-symbol))

(define-a-symbol-evaluator #\x
  (setf *program-has-halted-p* T))

;;; -------------------------------------------------------

(defmethod evaluate-the-symbol ((symbol character))
  (declare (type character symbol))
  (cond
    ((digit-char-p symbol)
      (append-to-the-buffer
        (digit-char-p symbol))
      (advance-to-the-next-symbol))
    
    ((track-element-p symbol)
      (follow-the-current-track))
    
    (T
      (error
        "The symbol ~c, located at the position (~d, ~d), is invalid ~
         and, hence, cannot be evaluated."
        symbol
        *ip-position-x*
        *ip-position-y*)))
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the program execution operations.          -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun evaluate-the-current-symbol ()
  "Evaluates the ``*GRID*'''s currently selected symbol and returns no
   value."
  (evaluate-the-symbol *current-symbol*)
  (values))

;;; -------------------------------------------------------

(defun execute-the-program ()
  "Repeatedly executes the contemporaneously selected ``*GRID*''
   instruction until the program has been terminated and returns no
   value."
  (loop until *program-has-halted-p* do
    (evaluate-the-current-symbol))
  (values))

;;; -------------------------------------------------------

(defun initialize-a-new-program (source)
  "Loads the piece of Pathfollow SOURCE code into the program
   ``*GRID*'', empights the instruction pointer (IP) on the start point,
   adjusts its incipial airt, and returns no value."
  (declare (type string source))
  (load-the-program-into-the-grid
    (convert-into-a-simple-string source))
  (locate-the-program-start-point)
  (move-to-the-program-start-point)
  (determine-the-initial-ip-direction)
  (setf *program-has-halted-p* NIL)
  (purge-the-buffer)
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the interpretation operations.             -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun interpret-the-Pathfollow-code (code)
  "Interprets the piece of Pathfollow source CODE and returns no value."
  (declare (type string code))
  (initialize-a-new-program code)
  (execute-the-program)
  (values))

;;; -------------------------------------------------------

(defun interpret-the-Pathfollow-code-lines (&rest code-lines)
  "Concatenates the CODE-LINES into a single piece of Pathfollow source
   code string, interprets the same, and returns no value."
  (declare (type (list-of string) code-lines))
  (interpret-the-Pathfollow-code
    (apply #'concatenate-the-lines code-lines))
  (values))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Test cases.                                                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Print the message "Hello, World!" to the standard output conduit.
(interpret-the-Pathfollow-code-lines
  "@-7-2-.-1-0-1-.-1-0-8-.-1-0-8-.-1-1-1-.-+"
  "                                        |"
  "+-0-1-.-4-1-1-.-1-1-1-.-7-8-.-2-3-.-4-4-+"
  "|"
  "+-8-.-1-0-0-.-3-3-.-x")

;;; -------------------------------------------------------

;; Truth-machine.
(interpret-the-Pathfollow-code-lines
  "  @"
  "  |"
  "  ;"
  "  v"
  "x-?>0-:-x"
  "  v"
  "  1"
  "  |"
  "+-1<+"
  "| | |"
  ": : |"
  "| v |"
  "+>+>+")

;;; -------------------------------------------------------

;; One-time line-based cat program.
(interpret-the-Pathfollow-code "@-;-:-x")

;;; -------------------------------------------------------

;; Perpetual iterance.
(interpret-the-Pathfollow-code-lines
  "@"
  "v"
  "+<+"
  "| |"
  "+-+")
