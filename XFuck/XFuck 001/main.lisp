;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; 
;; This program implements an interpreter for the esoteric programming
;; language "XFuck", invented by the Esolang user "Cordership" and
;; presented on November 7th, 2026, its indicium's commorancy an
;; extension's adhibition upon Urban Mueller's language "brainfuck",
;; the compass of whose pernancy bifurcates into an auctive measure to
;; the memory castaldy and arithmetic facilities appropriated verbatim
;; from its cleronomy, and an aefauld valorization appertaining to the
;; instruction set's conditional facilities; concomitantly retaining
;; the bilaterally infinite dispansion of the unsigned byte-valued cell
;; catena that forms the memory's tape.
;; 
;; 
;; Concept
;; =======
;; The XFuck programming language establishes an extension of
;; brainfuck's faculties by a twissel of investments; imprimis, the
;; incarnation of a supererogation anent the tape cell pointer's
;; movement and the arithmetical warklumes by a positive integer
;; argument in lieu of the entheus' insistance of the tacit mountance
;; of one (1) as the implicit operand; and, further but not merely
;; parhedral in its ramifications, the introduction of a conditional
;; execution instruction thilk instigates its moil once in the case of
;; the current cell value's owelty with the zero (0) guard.
;; 
;; == THE ARCHITECTURE: AN INFINITE DISPANSION OF UNSIGNED BYTES ==
;; Pursuing the ejusdem generic nomothesia in nearly all aspects of its
;; brainfuck cleronomy, XFuck's memory model complies to the
;; selfsame rules, the data castaldy's consignment limns a bilaterally
;; dispansion of cells, adight in a catena of units whose entreparted
;; dimensum is delineated by a scalar unsigned byte datum.
;; 
;; Occupying the closed integer interval of [0, 255], upon any bournes'
;; transgression a cell's state wraps around from the violated to the
;; overthwart extremum.
;; 
;; Operating upon this conformation, a mobile cell pointer homologates
;; a stillatim traversal athwart the tape's entirety.
;; 
;; 
;; Instructions
;; ============
;; XFuck's instruction set limns, in the conspectuity's cursory
;; application, concerning the lesser of the cleronomy's moeity, a
;; verbatim appropriation of the brainfuck stock-father's; natheless,
;; another quadruple desumed from this dation enjoys an improvement in
;; its capacitation by an explicit integer argument's affiliation;
;; while the ennead's patration owes its gendrure to a novel
;; conditional execution statement.
;; 
;; == OVERVIEW ==
;; The following apercu's cynosure shall be realized in a requisite
;; mete of gnarity's vouchsafement anenst the language's available
;; warklumes.
;; 
;; Please heed the underlining of succedaneous tmemata by a catena of
;; asterisks ("*"), intended for their substitution by actual XFuck
;; code in the program's ultimity.
;; 
;;   ------------------------------------------------------------------
;;   Command | Description
;;   ==================================================================
;;   MEMORY MANAGEMENT
;;   ------------------------------------------------------------------
;;   (>n)    | Translates the cell pointer {n} steps to the right.
;;     *     |---------------------------------------------------------
;;           | {n} must constitute an unsigned integer number greater
;;           | than zero (0).
;;           |---------------------------------------------------------
;;           | If {n} does not represent an unsigned integer number, an
;;           | error of the type "InvalidArgumentError" is signaled.
;;           |---------------------------------------------------------
;;           | This instruction constitutes a warklume desumed from
;;           | brainfuck's specification, but vouchsafed an auctive
;;           | and more potent designment in XFuck.
;;   ..................................................................
;;   (<n)    | Translates the cell pointer {n} steps to the left.
;;     *     |---------------------------------------------------------
;;           | {n} must constitute an unsigned integer number greater
;;           | than zero (0).
;;           |---------------------------------------------------------
;;           | If {n} does not represent an unsigned integer number, an
;;           | error of the type "InvalidArgumentError" is signaled.
;;           |---------------------------------------------------------
;;           | This instruction constitutes a warklume desumed from
;;           | brainfuck's specification, but vouchsafed an auctive
;;           | and more potent designment in XFuck.
;;   ==================================================================
;;   ARITHMETICS
;;   ------------------------------------------------------------------
;;   (+n)    | Increments the current cell value by a mountance of {n}.
;;     *     | If the new value transgresses the admissible upper mear
;;           | of 255, the cell state wraps around along the lower
;;           | bourne of zero (0).
;;           |---------------------------------------------------------
;;           | {n} must constitute an unsigned integer number greater
;;           | than zero (0).
;;           |---------------------------------------------------------
;;           | If {n} does not represent an unsigned integer number, an
;;           | error of the type "InvalidArgumentError" is signaled.
;;           |---------------------------------------------------------
;;           | This instruction constitutes a warklume desumed from
;;           | brainfuck's specification, but vouchsafed an auctive
;;           | and more potent designment in XFuck.
;;   ..................................................................
;;   (-n)    | Increments the current cell value by a mountance of {n}.
;;     *     | If the new value transgresses the admissible lower mear
;;           | of zero (0), the cell state wraps around along the upper
;;           | bourne of 255.
;;           |---------------------------------------------------------
;;           | {n} must constitute an unsigned integer number greater
;;           | than zero (0).
;;           |---------------------------------------------------------
;;           | If {n} does not represent an unsigned integer number, an
;;           | error of the type "InvalidArgumentError" is signaled.
;;           |---------------------------------------------------------
;;           | This instruction constitutes a warklume desumed from
;;           | brainfuck's specification, but vouchsafed an auctive
;;           | and more potent designment in XFuck.
;;   ==================================================================
;;   INPUT AND OUTPUT COMMERCE
;;   ------------------------------------------------------------------
;;   .       | Prints the character whose ASCII code concurs with the
;;           | current cell value to the standard output conduit.
;;           |---------------------------------------------------------
;;           | This instruction constitutes a warklume autochthonous to
;;           | the original brainfuck specification.
;;   ..................................................................
;;   ,       | Queries the standard input conduit for a character and
;;           | stores its ASCII code in the current cell.
;;           |---------------------------------------------------------
;;           | This instruction constitutes a warklume autochthonous to
;;           | the original brainfuck specification.
;;   ==================================================================
;;   CONTROL FLOW DUCTION
;;   ------------------------------------------------------------------
;;   [       | If the current cell value equals zero (0), moves the
;;           | instruction pointer (IP) forward to the matching "]"
;;           | token; otherwise perges as usual.
;;           |---------------------------------------------------------
;;           | This instruction constitutes a warklume autochthonous to
;;           | the original brainfuck specification.
;;   ..................................................................
;;   ]       | If the current cell value does not equal zero (0), moves
;;           | the instruction pointer (IP) back to the matching "["
;;           | token; otherwise perges as usual.
;;           |---------------------------------------------------------
;;           | This instruction constitutes a warklume autochthonous to
;;           | the original brainfuck specification.
;;   ..................................................................
;;   {       | If the current cell value does not equal zero (0), moves
;;           | the instruction pointer (IP) forward to the matching "{"
;;           | token; otherwise perges as usual.
;;           |---------------------------------------------------------
;;           | This instruction constitutes an adscititious member
;;           | forinsecal to the original brainfuck warklumes.
;;   ..................................................................
;;   }       | Designates the jump target for the "if" instruction
;;           | commencing in the matching prevenient "{" token, and
;;           | only navigated to when the respective antecedent is not
;;           | satisfied; otherwise retains no causatum.
;;           |---------------------------------------------------------
;;           | This instruction constitutes an adscititious member
;;           | forinsecal to the original brainfuck warklumes
;;   ------------------------------------------------------------------
;; 
;; 
;; Implementation
;; ==============
;; The patefaction of this interpreter has been actuated in the
;; programming language Common Lisp, the execution a bipartite gestion,
;; inchoating in the XFuck program's instructions' transcription into
;; representative operator-argument plasmatures, filsting as
;; parasceuastic molds, ere their subsequent evaluation.
;; 
;; The most peisant contribution, however, to whom a commorancy inwith
;; this project serves a vouchsafement is nevened in the "META" parser's
;; participation, a compound endowed with both bailiwicks of a lexical
;; analyzer (lexer), as a necessary parergon, and, in a paravaunt
;; agency, a recursive-descent parser, their reification's gendrure
;; ensues from the requisite Common Lisp source code's assemblage via
;; macros, rather than the coefficiency accoutred by immediate
;; functions.
;; 
;; For the treatise dedicated to this technique's elucidation, please
;; exercise your conspectuity on the section alow, endowed with the
;; euonym "META", as well as, partially and ordained in the wike of
;; supererogation, in the consequent "Appendices".
;; 
;; 
;; META
;; ====
;; META represents a technique airted at a recursive descent parser's
;; assemblage, its distinguishment's proprium that of the requisite
;; code's generation via a series of macros, aided in this endeavor by
;; dedicated "META" expression encapsulation structures, concluding in
;; the thus constructed behests' application onto the optated Common
;; Lisp object --- most commonly, but not necessarily, a source string.
;; 
;; == THIS TREATISE'S CONSTITUTION ==
;; The treatise in its entirety may receive an entreparting into the
;; following logical compartments, whose enumeration conflates exactly
;; with the consequent sections' ordonnance:
;; 
;;   (1) What are META's goals?
;;       The purpose vindicating the META technique's gendrure will
;;       receive its condeign elucidations.
;;   
;;   (2) How does a typical META invocation appear?
;;       An exemplary code tmema, intended as a forbisen for a META
;;       parser utilization, demonstrates the foundational design.
;;   
;;   (3) What constitutes META's unique diorism?
;;       The propria edifying the provenance of META's discrepancy from
;;       common parsers will be enumerated.
;;   
;;   (4) How does META achieve its objectives?
;;       With the objective of compendiousness, the commodities
;;       appurtenancing META with the appuis for its onuses'
;;       satisfaction will be bewrayed, including in particular two
;;       species of macros. The thus begotten inchoate gnarity shall
;;       administer a parasceve to the later sections, with special
;;       regard the points -> (7) and -> (8), inwith those bailiwick
;;       are immersed the concrete implementation details.
;;   
;;   (5) How does META compare to regular expressions?
;;       Those aspects that serve in the alligation betwixt META and
;;       widespread regular expressions, as well as such acting in the
;;       agency of the twissel's merists, shall be reproduced.
;;   
;;   (6) Which META language constructs are defined and how do they
;;       correspond to Common Lisp?
;;       The object-oriented design to whom the reification of META's
;;       theoretical potentials to actual entelechia is assigned, with
;;       a special cynosure on the representative classes, enjoy their
;;       woning in this locality. A fortiori, the feelefold META
;;       constructs and their generalized expressions are mapped to
;;       tangible classes.
;;   
;;   (7) What code fragments do the META constructs generate?
;;       The champarty in which functions, macros, and classes announce
;;       their engagement with the purpose of the parser code's
;;       assemblage express their statements in this parcel. The thus
;;       established dispansion, however, does not yet encompass the
;;       kenspeckle regular-expression-like syntaxis commorant in META;
;;       the accommodation for this aspect shall be the succeeding
;;       point -> (8).
;;   
;;   (8) How do reader macros form the regular-expression-like syntax?
;;       The definitions of reader macros thilk install a bespoke
;;       syntax, in its designment and syntomy an aspirant of regular
;;       expressions, are capacitated for their extraction.
;; 
;; == A PROEM CONCERNING THE IMPLEMENTATION'S DIORISMS ==
;; This treatise shall not be encumbered with the wite of lapsing in
;; certain peisant aspects' rubrication, inwith whose perimeter
;; deviations and extensions of the original META principle germinate:
;; 
;;   (1) REDUCTION TO STRINGS
;;       Maugre the versatility whose inherence in META redes the same
;;       meritous of plaudit, a compass not curtailed of lists and
;;       other forms as a compernage to the traditional string
;;       processing, this treatise's cynosure, as a consilience with the
;;       project's implementation, constricts itself to the latter
;;       subject only, scilicet, character sequences as the parsing
;;       effort's material.
;;   
;;   (2) RAMOSITY IN THE META OBJECT HIERARCHY
;;       A META expression's physical manifestation in Baker's
;;       implementation [baker1991prag] emerges in a single structure
;;       class' guise, employing as the requisite form's enscapsulation
;;       a field of a generic type, and for the discriminating criterion
;;       in the behavior's selection a sentinel character.
;;       
;;       The implementation deployed in this project, on the other hand,
;;       attends to a ramosity endowed with an elevated intricacy, by
;;       establishment of a dedicated class for each member of the
;;       quintuple META constructs. Two ultimities' emergences may be
;;       attested in this approach; imprimis, each ensconcing class
;;       bears the contingency for its specific form's concrete
;;       delineation, in the tally and types appertaining to such. As an
;;       example adduced, the META sequence and alternative constructs
;;       expect a list enumerating zero or more forms; a type test's
;;       reliance registers a twissel; while repetition and evaluation
;;       do not mandate an accompt aboon an aefauld membership.
;;       
;;       A second behoovable chevisance parlays of the capacity for
;;       dispatchments on the discrepant classes as succedanea to the
;;       original choice's case switch by the affiliated character slot.
;;   
;;   (3) DISCREPANCY IN THE INTERFACE
;;       A twain of deviations in conjunction with the nominal and
;;       interface subjects serve as kenspeckle merists from the
;;       provenance's design.
;;       
;;       Anent the agnomination's choice, a preponderance among the
;;       functions' and macros' monikers experiences a reformulation,
;;       in their caract both latreutical as the fulfilled wikes'
;;       more lucid significations, and, an overthwart to a bote, a
;;       fount to an enhaused nimiety's incursion. As a forbisen, the
;;       entry point, the macro "matchit", transforms through a change
;;       in its stevening to "match-expression".
;;       
;;       In the pertinence of its structural digression from the source,
;;       this implementation peracts a curtailment in the operative
;;       multitude, whence merely two indurated routines enjoy an
;;       admission. For instance, both the "matchit" and matchtype"
;;       macros are dispelled in favor of their epiphenomena's
;;       incorporation in the respective "compile-expression" functions.
;; 
;; 
;; == META'S TELOS: A PARSER OSTENDING A COMPENDIOUS SYNTAX ==
;; The telos comprising META's encheson of pursuit appertains to a
;; scannerless parser, one whose lexical analyzer (lexer) establishes
;; an item of the conjoined haecceity, the efforts of which capacitate
;; the same with its wikes' attendance, while a compendiousness limning
;; an approximation to the regular expressions' acquaintance designs a
;; paravaunt obbligato.
;; 
;; In an eath diction's conveyance, the META concept allows a parser
;; to be constructed utilizing a syntax desumed from regular
;; expressions, however, inserted directly into the surrounding Common
;; Lisp program, rather than communicated as a string of directives.
;; 
;; == META'S DESIGN: AN EXAMPLE ==
;; The alow forbisen shall furnish an endeictic vallidom to the META's
;; traditional bailiwicks. A simplistic demonstration, this parser
;; accepts a single digit, either unsigned or preceded by a plus "+" or
;; minus "-" symbol.
;; 
;; The first code tmema ostends the invocation of "match-expression" in
;; a form maintaining fealty to its pursued syntomy:
;; 
;;   (let ((sign              +1)
;;         (current-character NIL))
;;     (declare (type (member +1 -1)      sign))
;;     (declare (type (or null character) current-character))
;;     
;;     ;; Match a single signed or unsigned digit.
;;     (match-expression
;;       [ { #\+ [#\-! (setf sign -1)] !T }
;;         @(digit current-character) ])
;;     
;;     (print (list sign current-character)))
;; 
;; The aboon example's second rendition, maintaining owelty in all
;; aspects, introduces a few opiferous descants in the
;; "match-expression" segment:
;; 
;;   (let ((sign              +1)
;;         (current-character NIL))
;;     (declare (type (member +1 -1)      sign))
;;     (declare (type (or null character) current-character))
;;     
;;     ;; Match a single signed or unsigned digit.
;;     (match-expression
;;       [
;;         {
;;           ;; If a plus sign follows, consume it without further
;;           ;; epiphenomena, as the default "sign" variable's value
;;           ;; already equals +1.
;;           #\+
;;           
;;           ;; If a minus sign follows, consume it and set the "sign"
;;           ;; variable to -1.
;;           [
;;             #\-
;;             !(setf sign -1)
;;           ]
;;           
;;           ;; If no sign follows, accept the optional sign's absence
;;           ;; and progress without consuming the probed character.
;;           !T
;;         }
;;         
;;         ;; Expect a single digit and store it in the
;;         ;; CURRENT-CHARACTER.
;;         @(digit current-character)
;;       ]
;;     )
;;     
;;     (print (list sign current-character)))
;; 
;; Finally, a tantamount to the META parser's compendious form, the same
;; is molded by several reader macros' adminiculum, shall be adduced.
;; Please heed the complex expression commencing with the "and" form:
;; 
;;   (let ((sign              +1)
;;         (current-character NIL))
;;     (declare (type (member +1 -1)      sign))
;;     (declare (type (or null character) current-character))
;;     
;;     ;; Match a single signed or unsigned digit without naiting the
;;     ;; compendious META syntax.
;;     (and (or (current-character-equals-p #\+)
;;              (and (current-character-equals-p #\-)
;;                   (setf sign -1))
;;              T)
;;          (current-character-is-of-type-p digit current-character))
;;     
;;     (print (list sign current-character)))
;; 
;; 
;; == META'S DIORISMS: PROPRIA DIVERGING FROM TRADITIONAL PARSERS ==
;; A set comprehending several diorisms appertains to this species of
;; solution:
;; 
;;   (1) META ASSEMBLES THE PARSER CODE VIA MACROS:
;;       META proceeds by the recursive descent parser code's
;;       assemblage, ere thilk's adhibition, rather than the
;;       necessitated functions' definitions and invocations, as would
;;       be a common solution's approach.
;;       
;;       This entelechy stems from the Common Lisp macro concept's
;;       potentials, acting in an agency cognate to source code
;;       "templates", these, at the intended instant's execution,
;;       actuate their efficacy, employing the succedaneous sections
;;       as dynamically reacting constituents.
;;       
;;       Macros, expressed in lucid verbs, build Common Lisp code,
;;       while functions present, as in any other programming language,
;;       a computed result.
;;   
;;   (2) META PROVIDES A REGULAR-EXPRESSION-LIKE SYNTAX:
;;       The product's syntomy as an express bourne partaking of this
;;       concept's haecceity experiences its communication via a
;;       particular species of macros: the reader macros.
;;       
;;       As a divergent faculty, these constructs in their potentiation
;;       achieve a bespoke language's immediate insertion into the
;;       circumambient code, rather than as an advenient and, in its
;;       design, forinsecal string object. As a corollary, the mimicry
;;       of regular expressions becomes part of the Common Lisp syntax
;;       itself.
;;   
;;   (3) META'S CONCEPTS EXTEND TO ANY SPECIES OF SOURCE:
;;       As counterdistinguished from the traditional aspect of a
;;       parser's provenance, META's potency does not thole a
;;       constriction to strings as the sole subject of a parsing
;;       effort: The abstract nature of this technique homologates an
;;       extension across any Common Lisp form recluded to the
;;       implementor's apprehension.
;;       
;;       This allowance encompasses, without the claim of exhaustion,
;;       lists and numeric objects. The versatility embodied in this
;;       Procrustean mode of application enables, for instance, the
;;       parsing of Common Lisp argument lists themselves via a
;;       dedicated META parser implementation.
;;       
;;       The elevated capacitation's commorancy emerges from the META
;;       parser's coefficient engagement with reader macros, the same
;;       permit the substitution of the Common Lisp reader for a bespoke
;;       lexical analyzer and parser solution. In some sense, a reader
;;       macro halts the infrastructure apportioned the responsibility
;;       of the Lisp source code's consumption and interpretation and
;;       consigns this onus to the programmer's own castaldy. The code
;;       tmema produced by the developer-supplied reader macro callback
;;       function is subsequently invoked as if having naturally been
;;       part of the overall program.
;; 
;; 
;; == META'S WARKLUMES: MACROS THAT ASSEMBLE AND CURTAIL CODE ==
;; A twifold agency befalls the available Common Lisp macro variants'
;; competences and dispands its necessitation across an equinumerant
;; membership from thilk; scilicet, imprimis, general macros for the
;; recursive descent parser code's assemblage on one hand, and reader
;; macros for the bespoke regular-expression-like syntaxis' provision
;; on the other.
;; 
;; More details in an exposition shall be furnished by this epexegetical
;; listing:
;; 
;;   (1) GENERAL MACROS ASSEMBLE THE PARSER CODE:
;;       General macros are ordained to the recursive descent parser
;;       code's assemblage, the same ultimately produces an interplay of
;;       source string element accesses, character equality tests, type
;;       comparisons, logical combinations involving "and" as well as
;;       "or", and iterances.
;;       
;;       Maintaining fealty with the highest mete of comprehensiveness'
;;       tenability, macros define substitutions by replacing one form
;;       by an arbitrary account of other forms. Pursuing the covergence
;;       with our particular case, expressed via the "defmacro"
;;       facility, a macro limns a tantamount of a function that does
;;       not evaluate its arguments and which assembles and returns a
;;       program, contingently enriched with succedaneous fragments,
;;       which subsequently is executed.
;;       
;;       In an eather diction, while a function yields a resulting
;;       value, a macro produces a program that, after its execution,
;;       yields a resulting value.
;;       
;;       META's deployment of macros aspires the production of a
;;       parser's requisite instruction sequence by the assemblage of
;;       several code tmemata, each a dedicated macro's contribution.
;;   
;;   (2) READER MACROS PROVIDE A REGULAR-EXPRESSION-LIKE SYNTAX:
;;       Reader macros act in an opiferous modus as the warklumes for
;;       the syntactical syntomy's accomplishment, thilk encompasses
;;       the mimicry of regular expressions.
;;       
;;       Counterdistinguished from the preponderantly dispensed
;;       consuetude of such expressions' conveyance in a string form,
;;       the reader macro capacitates the Common Lisp syntaxis'
;;       veridicous modulation, whence ensues the possibility to insert
;;       META's variation of this "regular expression" immediately into
;;       the code in the circumambiency, vanquishing the discrepancy
;;       betwixt the language's autochthonous and META's adscititious
;;       provisions.
;; 
;; 
;; == META'S CAPABILITIES ==
;; A septuple membership exhausts the parser's foundry concerning those
;; operations on the source string that needs-cost ought to subsume
;; into the provision for its realization, and which, ensuing from a
;; higher mete of diligence's adhibition, differentiate into "atomic"
;; actions, operating with immediacy's puissance on the objects of
;; deliberation, such encompass the characters and strings, and a
;; paregal tier of facilities, incolants of a superimposed meta-level,
;; inwith whose bailiwick is integrated the combination of atomic and
;; meta expressions into a superior formation of complexes.
;; 
;; The following enumeration's dever shall be the seven constituents'
;; presentation and explication:
;; 
;;   (1) CHARACTER EQUALITY TEST
;;       > Purpose:
;;         Advancement to the next character in the source, without
;;         the probed element's capture, upon its equality to a
;;         specified character.
;;       > Procedure:
;;         Juxtaposes the source's current character with a guard
;;         character.
;;         If both are equal, advances the position cursor to the
;;         source's subsequent character, without a concomitant storage
;;         of the successfully probed element, and returns a Boolean
;;         value of "true".
;;         If the characters differ, no advancement transpires, and a
;;         Boolean "false" value is delivered.
;;   
;;   (2) STRING EQUALITY TEST
;;       > Purpose:
;;         Consumption of a string tmema in the source, without a
;;         capture, upon its equality to a specified string.
;;       > Procedure:
;;         Juxtaposes the characters in the source commencing with the
;;         current one with a specified guard string.
;;         If both are equal, advances the position cursor to the
;;         location in the source immediately succeeding the matched
;;         section, without a concomitant storage of the probed
;;         character sequence, and returns a Boolean value of "true".
;;         If the strings differ, no advancement transpires, and a
;;         Boolean "false" value is delivered.
;;   
;;   (3) CHARACTER TYPE TEST
;;       > Purpose:
;;         Assignment of a character to a place (variable) upon its
;;         compliance with a specified type.
;;       > Procedure:
;;         Determines whether the source's current character complies
;;         with a given type, represented by a type specifier.
;;         If a type compatibility can be ascertained, stores the
;;         successfully probed character in a place (variable), advances
;;         the position cursor to the next character in the source, and
;;         returns a Boolean value of "true".
;;         Upon a mismatch in the character's type, neither an
;;         assignment nor an advancement transpire, and a Boolean
;;         "false" value is delivered.
;;   
;;   (4) SEQUENTIAL MATCHING
;;       > Purpose:
;;         Definition of a finite sequence of characters, string, or
;;         META expression thilk must match in their specified order and
;;         in their entirety.
;;       > Procedure:
;;         Establishes an "AND"-combination of the sequence's members,
;;         where each such element is matched via its personal
;;         "compile-expression" operation invocation's result.
;;   
;;   (5) ALTERNATIVE MATCHING
;;       > Purpose:
;;         Definition of an ordered list of choices, each such either
;;         a character, a string, or a META expression, where at least
;;         one alternative must match.
;;       > Procedure:
;;         Establishes an "OR"-combination of the alternative's members,
;;         where each such option is matched via its personal
;;         "compile-expression" operation invocation's result.
;;   
;;   (6) REPETITION
;;       > Purpose:
;;         Repeated matching of the same character, string, or a META
;;         expression for zero or more times.
;;       > Procedure:
;;         Repeatedly invokes the form's "compile-expression" operation,
;;         as long as the same does not return a Boolean "false" result.
;;         In the case of siccan negative response terminates the
;;         iterance, and returns a Boolean value of "true".
;;   
;;   (7) EVALUATION
;;       > Purpose:
;;         Execution of an arbitrary form, including the contingency
;;         for epiphenomena.
;;       > Procedure:
;;         Evaluates the form and returns its result. A Boolean value of
;;         "true" is construed as a successful match's signification,
;;         while a "false" response amounts to a mismatch.
;; 
;; 
;; == META'S CAPABILITIES MAPPED TO OBJECTS OF DELIBERATION ==
;; The kithe's vouchsafement anenst the avails for character
;; perquisitions and those facilities devoted to more potent services
;; shall constitute a tabular exposition's hypostasis, whence will
;; derive an equiparation betwixt the requisite devers and their
;; representatives as constituting the responsibilities' recipients:
;; 
;;   ------------------------------------------------------------------
;;   # | Task                    | Object of deliberation
;;   --+-------------------------+-------------------------------------
;;   1 | Character equality test | character
;;   ..................................................................
;;   2 | String equality test    | string
;;   ..................................................................
;;   3 | Character type test     | META type test
;;   ..................................................................
;;   4 | Sequential matching     | META sequence
;;   ..................................................................
;;   5 | Alternative matching    | META alternative
;;   ..................................................................
;;   6 | Repetition              | META repetition
;;   ..................................................................
;;   7 | Code evaluation         | META evaluation
;;   ------------------------------------------------------------------
;; 
;; 
;; == A PROEM: META'S SYNTAXIS AND COMPETENCES ==
;; An inchoation of gnarity's conveyance concerning META's syntax and
;; competences shall be the following tabular interlude; their
;; spatial allocation in particular vindicated as a parasceuastic
;; accoutrement prevenient to the juxtaposition with the regular
;; expression design.
;; 
;; Please heed that succedaneous content is demarcated by a catena of
;; asterisks ("*") limning an underline.
;; 
;;   ------------------------------------------------------------------
;;   META construct   | Role         | Purpose
;;   -----------------+--------------+---------------------------------
;;   [ f1 f2 ... fN ] | sequence     | Expects all forms, F1 through
;;     ** ** *** **   |              | FN, to succeed in this order.
;;   ..................................................................
;;   { a1 a2 ... aN } | alternatives | Expects at least one form among
;;     ** ** *** **   |              | A1 through AN to succeed.
;;   ..................................................................
;;   $ form           | repetition   | Repeats the Common Lisp FORMS
;;     ****           |              | zero or more times.
;;   ..................................................................
;;   @( type place )  | type test    | Tests the current source
;;      **** *****    |              | character for its compliance a
;;                    |              | TYPE specifier and, if positive,
;;                    |              | stores the character in the
;;                    |              | PLACE.
;;   ..................................................................
;;   ! form           | evaluation   | Executes an arbitrary piece of
;;     ****           |              | Common Lisp code, the FORM, and
;;                    |              | returns its value.
;;   ------------------------------------------------------------------
;; 
;; Upon an epexegesis desideration, the following two entries, for
;; character and string literals, may valorize the compendious dation.
;; 
;; Please heed that succedaneous content is demarcated by a catena of
;; asterisks ("*") limning an underline.
;; 
;;   ------------------------------------------------------------------
;;   Expression       | Role         | Purpose
;;   -----------------+--------------+---------------------------------
;;   character        | literal      | Expects the current source
;;   *********        | character    | character to comply with the
;;                    |              | specified CHARACTER.
;;   ..................................................................
;;   string           | literal      | Expects the character sequence
;;   ******           | string       | commencing at the current source
;;                    |              | position to comply with the
;;                    |              | specified STRING.
;;   ..................................................................
;;   [ f1 f2 ... fN ] | sequence     | Expects all forms, F1 through
;;     ** ** *** **   |              | FN, to succeed in this order.
;;   ..................................................................
;;   { a1 a2 ... aN } | alternatives | Expects at least one form among
;;     ** ** *** **   |              | A1 through AN to succeed.
;;   ..................................................................
;;   $ form           | repetition   | Repeats the Common Lisp FORMS
;;     ****           |              | zero or more times.
;;   ..................................................................
;;   @( type place )  | type test    | Tests the current source
;;      **** *****    |              | character for its compliance a
;;                    |              | TYPE specifier and, if positive,
;;                    |              | stores the character in the
;;                    |              | PLACE.
;;   ..................................................................
;;   ! form           | evaluation   | Executes an arbitrary piece of
;;     ****           |              | Common Lisp code, the FORM, and
;;                    |              | returns its value.
;;   ------------------------------------------------------------------
;; 
;; 
;; == CORRELATION BETWIXT META AND REGULAR EXPRESSIONS ==
;; Regular expressions as an entheus to the META technique's aesthetics,
;; despite the presence of a discrepancy constructed by both META's
;; failure to accomplish an equipollence with its inspiration, and
;; several dioristic features' absence along the overthwart airt, are
;; merited a further effort of juxtaposition:
;; 
;;   ------------------------------------------------------------------
;;   META construct   | Role         | Regular expression
;;   -----------------+--------------+---------------------------------
;;   [ f1 f2 ... fN ] | sequence     | sequence
;;   ..................................................................
;;   { a1 a2 ... aN } | alternatives | union
;;   ..................................................................
;;   $ form           | repetition   | Kleene star
;;   ..................................................................
;;   @( type place )  | type test    | (none)
;;   ..................................................................
;;   ! form           | evaluation   | (none)
;;   ------------------------------------------------------------------
;; 
;; 
;; == META IS RANKED ALOW THE POTENTIALS OF REGULAR EXPRESSIONS ==
;; Maugre its status as one blemished by an eloigment from the entire
;; competences embodied in regular expressions, META's capacitation lays
;; its amplection around a rather extensively measured set of solutions
;; to common problems, including, without an exhaustive potential's
;; claim, the parsing of integer and floating-point numbers and Common
;; Lisp's own lambda lists.
;; 
;; 
;; == FROM PRACTICAL META CONSTRUCTS TO ABSTRACT META EXPRESSIONS ==
;; The necessity to accommodate a linguistic reference to the
;; regular-expression-like constructs whose collaboration edifies META's
;; operative contingencies conditions a hafted terminology's
;; introduction for these five warklumes, the abstract
;; "META expressions", the same, in conjunction with their represented
;; concepts, shall be ostended alow:
;; 
;;   ------------------------------------------------------------------
;;   META construct   | Role                | META expression
;;   -----------------+---------------------+--------------------------
;;   [ f1 f2 ... fN ] | and,                | META sequence
;;                    | concatenation,      | 
;;                    | sequence            | 
;;   ..................................................................
;;   { a1 a2 ... aN } | or,                 | META alternative
;;                    | alternative         | 
;;   ..................................................................
;;   $ form           | repeat/while,       | META repetition
;;                    | Kleene star,        | 
;;                    | zero or more times  | 
;;   ..................................................................
;;   @( type place )  | type test           | META type test
;;   ..................................................................
;;   ! form           | evaluation          | META evaluation
;;   ------------------------------------------------------------------
;; 
;; 
;; == EACH META CONSTRUCT CORRESPONDS TO A LISP CONTROL STRUCTURE ==
;; From the nortelry about the META parser's purpose as a transcription
;; originating in a peculiar syntax and concluding in a tantamount
;; Common Lisp code tmema's yield, a juxtaposition betwixt the former,
;; this being META constructs, and the latter's standard Common Lisp
;; functions and macros, may be established.
;; 
;; Please heed that neither are this owelties measured aboon a
;; contingency for the implementation, one of several possible
;; solutions, nor do they necessarily impose a physical consanguinity
;; in the resulting Common Lisp output.
;; 
;;   ------------------------------------------------------------------
;;   META construct   | Role         | Modeled Common Lisp
;;                    |              | control structure
;;   -----------------+--------------+---------------------------------
;;   [ f1 f2 ... fN ] | sequence     | AND
;;   ..................................................................
;;   { a1 a2 ... aN } | alternatives | OR
;;   ..................................................................
;;   $ form           | repetition   | DO
;;                    |              | LOOP WHILE
;;   ..................................................................
;;   @( type place )  | type test    | TYPEP
;;   ..................................................................
;;   ! form           | evaluation   | EVAL
;;   ------------------------------------------------------------------
;; 
;; 
;; == META CONSTRUCTS AND THEIR CAUSATA ==
;; META's approximate equiparation with regular expressions furnishes
;; the provenance of its reader macro syntaxis' affiliation with the
;; corresponding META expression constructs' propria.
;; 
;; The quintuple of syntactical diorisms whose champarty conditions the
;; META parser's kenspeckle syntomy shall accompt for the following
;; tabulation's cynosure.
;; 
;; Please heed that succedaneous content is demarcated by a catena of
;; asterisks ("*") limning an underline.
;; 
;;   ------------------------------------------------------------------
;;   META construct   | Role
;;   -----------------+------------------------------------------------
;;   [ f1 f2 ... fN ] | SEQUENCE: Succeeds if all of its members, F1
;;     ** ** *** **   | through FN, probed in the specified order,
;;                    | match; otherwise fails.
;;                    |------------------------------------------------
;;                    | An empty sequence complex always succeeds.
;;                    |------------------------------------------------
;;                    | F1 through FN designate a series of zero or
;;                    | more arbitrary forms.
;;   ..................................................................
;;   { a1 a2 ... aN } | ALTERNATIVE: Succeeds if any of its options,
;;     ** ** *** **   | A1 through AN, probed in the specified order,
;;                    | matches; otherwise fails.
;;                    |------------------------------------------------
;;                    | An empty alternative complex always fails.
;;                    |------------------------------------------------
;;                    | A1 through AN designate a series of zero or
;;                    | more arbitrary forms.
;;   ..................................................................
;;   $ form           | KLEENE STAR: Always succeeds, matching the
;;     ****           | FORM zero or more times while its evaluated
;;                    | result is non-``NIL''; concludes if the ``NIL''
;;                    | value is produced by the FORM.
;;                    |------------------------------------------------
;;                    | The FORM may be any form.
;;   ..................................................................
;;   @( type place )  | TYPE TEST: Succeeds if the currently probed
;;      **** *****    | source element complies with the TYPE
;;                    | specifier, upon confirmation storing the
;;                    | indagated element in the PLACE; otherwise fails
;;                    | without any assignment.
;;                    |------------------------------------------------
;;                    | The TYPE must be a valid type specifier,
;;                    | connable for a fathom via the "typep" function.
;;                    |------------------------------------------------
;;                    | The PLACE must be a ``setf''-able place.
;;   ..................................................................
;;   ! form           | EVALUATION: Evaluates the FORM and succeeds if
;;     ****           | the same produces a non-``NIL'' result;
;;                    | otherwise fails.
;;                    |------------------------------------------------
;;                    | The FORM may be any form.
;;   ------------------------------------------------------------------
;; 
;; 
;; == META CONSTRUCTS AND THE LISP CODE THEY GENERATE ==
;; Conceived similiter in its objectives to reader macros, whose
;; capacitation's entelechy realizes in a custom syntaxis' manual
;; conversion into valid Common Lisp code, the five META-introduced
;; specimens in their ultimity pursue the telos of their compendious
;; construction's transliteration into the responsible META expressions.
;; 
;; The following tabulation's dation involves a treatise on the Lisp
;; code tmemata produced by each such reader macro.
;; 
;; Please heed that succedaneous content is demarcated by a catena of
;; asterisks ("*") limning an underline.
;; 
;;   ------------------------------------------------------------------
;;   META construct   | Generated Common Lisp code
;;   -----------------+------------------------------------------------
;;   [ f1 f2 ... fN ] | Generates and returns a Common Lisp code tmema
;;     ** ** *** **   | which evaluates the forms F1 through FN,
;;                    | returning, if all match, the desinent form's
;;                    | result as a mark of success; otherwise, for the
;;                    | first failing member, the traversal immediately
;;                    | aborts with a ``NIL'' return value as the
;;                    | failure's signification.
;;   ------------------------------------------------------------------
;;   { a1 a2 ... aN } | Generates and returns a Common Lisp code tmema
;;     ** ** *** **   | which probes the forms A1 through AN, returning
;;                    | the result of first among these alternatives
;;                    | which produces a non-``NIL'' answer; if all
;;                    | options fail, the abortive ``NIL'' value is
;;                    | returned.
;;   ..................................................................
;;   $ form           | Generates and returns a Common Lisp code tmema
;;     ****           | which repeatedly evaluates the FORM until the
;;                    | the same produces a ``NIL'' result, and finally
;;                    | responds with a ``boolean'' value of ``T'' as
;;                    | a constant signification of success.
;;                    |------------------------------------------------
;;                    | In corollary, this META expression always
;;                    | succeeds, even if the FORM matches zero times.
;;   ..................................................................
;;   @( type place )  | Generates and returns a Common Lisp code tmema
;;      **** *****    | which probes the source string's current
;;                    | character for its compatibility with the TYPE
;;                    | specifier, on confirmation storing this subject
;;                    | of the docimasy in the PLACE, and finally
;;                    | producing a ``boolean'' value of ``T''; in the
;;                    | case of the type indagation's failure, a
;;                    | ``NIL'' return value is communicated.
;;   ..................................................................
;;   ! form           | Evaluates the FORM and returns its result.
;;     ****           |------------------------------------------------
;;                    | Whether this META expression shall be construed
;;                    | as matching or failing depends on the FORM's
;;                    | return value, with a non-``NIL'' output limning
;;                    | the positive case's tantamount, and the ``NIL''
;;                    | output the abortive counterpart.
;;                    |------------------------------------------------
;;                    | This META expression homologates the
;;                    | introduction of epiphenomena in the parsing
;;                    | emprise.
;;   ------------------------------------------------------------------
;; 
;; 
;; == EACH META EXPRESSION IS MOLDED INTO A COMMON LISP CLASS ==
;; In a mode agnostic to the programming language's splanchnic hyle,
;; the quintuple avail of META constructs may be colocated to abstract
;; concepts, chosen in this treatise inwith the terminology of
;; "META expressions". Perambulating in the athwart direction, a diction
;; compernage to the highest echelon of reification, the Common Lisp
;; implementation itself, parlays of the manifesting "META classes".
;; 
;; The vincula betwixt the META *constructs*, whose deployment in the
;; program in this exact form entalents our optations, their abstract
;; notions as META *expressions*, and the implementation in Common Lisp
;; as META *classes* shall limn the following tabulation's cynosure:
;; 
;;   ------------------------------------------------------------------
;;   META construct   | META expression   | Implementing Lisp class
;;   -----------------+-------------------+----------------------------
;;   [ f1 f2 ... fN ] | META sequence     | META-Sequence
;;   ..................................................................
;;   { a1 a2 ... aN } | META alternative  | META-Alternative
;;   ..................................................................
;;   $ form           | META repetition   | META-Repetition
;;   ..................................................................
;;   @( type place )  | META type test    | META-Type-Test
;;   ..................................................................
;;   ! form           | META evaluation   | META-Evaluation
;;   ------------------------------------------------------------------
;; 
;; 
;; Avaunting from the foundational wikes apportioned to the objects of
;; deliberation, as referenced by an acquaintance in the section
;; "META'S CAPABILITIES MAPPED TO OBJECTS OF DELIBERATION", which, upon
;; an optation's pique please consult aboon, an equiparation betwixt the
;; responsibilities and the objects which form the "compile-expression"
;; function's aefauld parameter, represented by the class names, shall
;; be the following adduction's hyle:
;; 
;;   ------------------------------------------------------------------
;;   # | Task                    | "compile-expression" parameter
;;   --+-------------------------+-------------------------------------
;;   1 | Character equality test | character
;;   ..................................................................
;;   2 | String equality test    | string
;;   ..................................................................
;;   3 | Character type test     | META-Type-Test
;;   ..................................................................
;;   4 | Sequential matching     | META-Sequence
;;   ..................................................................
;;   5 | Alternative matching    | META-Alternative
;;   ..................................................................
;;   6 | Repetition              | META-Repetition
;;   ..................................................................
;;   7 | Code evaluation         | META-Evaluation
;;   ------------------------------------------------------------------
;; 
;; 
;; == META'S OPERATIONS: A FUNCTION IN 7 VARIATIONS, AND ONE MACRO ==
;; META's original implementation, a treatise capable of consultation in
;; [baker1991prag], wists of a champarty partaking in by both macros and
;; functions, in which case the formers enjoy a more peisant parcery's
;; recipience in both significance and tally.
;; 
;; Maugre its foundational principles' retention, the solution pursued
;; in this project inclines towards an athwart partage's commitment,
;; inwith whom the devers' allocation favor the functional agents, while
;; concrediting an aefauld macro with an actual participation.
;; 
;; 
;; == "COMPILE-EXPRESSION" FUNCTION AND "MATCH-EXPRESSION" MACRO ==
;; An octuple contingent for operative warklumes, its partage that of
;; a septuple appropriation inwith a single function's variation, its
;; nimiety in ramosity a perclose begotten from the moult species of
;; objects conceivable to entrepart therein, and an aefauld macro whose
;; exclusive contribution registers the aforementioned function's
;; invocation, homologating, by its very nature, a more comfortable
;; syntaxis in the invocation, exhausts the META parser's foundational
;; interface.
;; 
;; The function, specialized on its sole argument to match a septuple of
;; contingencies, the "expression", is nemned:
;; 
;;   compile-expression (expression)
;; 
;; The dependent macro appropriates the agnomination:
;; 
;;   match-expression (expression)
;; 
;; An apercu concerning the function's seven forms shall be adduced
;; alow, entertaining as an additament the cognate macro:
;; 
;; compile-expression (expression : character)
;; compile-expression (expression : string)
;; compile-expression (expression : META-Alternative)
;; compile-expression (expression : META-Evaluation)
;; compile-expression (expression : META-Repetition)
;; compile-expression (expression : META-Sequence)
;; compile-expression (expression : META-Type-Test)
;;   A function which generates the Common Lisp code for testing the
;;   current input source character, or a sequence of character
;;   commencing at the current position into the source, against a
;;   desired character or string; or which, in the case of a
;;   META-Object, probes its compliance with the source content
;;   starting at the current position.
;;   
;;   Upon a match's confirmation, this code accompasses the epiphenomena
;;   defined in the actuated macros "match-content" or "match-type", or
;;   any causata produced by the META-Object's inner workings, which
;;   might, as a concomitant to the prevenient twain, involve the
;;   "compile-expression" function's recursive invocation. In any case,
;;   the thus produced code fragment returns a generalized boolean
;;   value of "true".
;;   
;;   If no success could be attested, the code tmema incorporates the
;;   presentation of a generalized boolean value of "false".
;;   
;;   This function is utilized by the higher-level "match-expression"
;;   macro, which please see.
;; 
;; match-expression (expression)
;;   A macro which invokes the function "compile-expression" with its
;;   EXPRESSION as the sole argument and returns the code fragment
;;   produced by the same function.
;; 
;; 
;; == AN INCHOATE SPECIFICATION OF "COMPILE-EXPRESSION" ==
;; == AND "MATCH-EXPRESSION"                            ==
;; The following treatise's hyle shall accept the "compile-expression"
;; function seven-fold contingency and the sole macro, which in two
;; tiers attain their collaborative entelechy, proceeding from the
;; top-level conspection to the lower stratum.
;; 
;; --------------------------------------------------------------------
;; 
;; << function/method >>
;; compile-expression (expression : character)
;; compile-expression (expression : string)
;; compile-expression (expression : META-Object)
;;   Generates and returns a Common Lisp code fragment which probes the
;;   expression for its compatibility with the input source's current
;;   state, that is, its contemporaneously selected character or
;;   characters, responding with a generalized boolean "true" value
;;   upon its conformation, otherwise with "false".
;;   
;;   The following principles apply to the expression in dependency
;;   upon its concrete type or class:
;;   
;;     (a) If the expression represents a character, the generated code
;;         probes the current source character for its presence and
;;         concomitant equality with the expression, itself being a
;;         character.
;;         
;;         Upon the owelty's affirmation, the source's position cursor
;;         is advanced to the next character, while concomitantly a
;;         Boolean value of "true" is returned.
;;         
;;         In the case of the source character's absence or its mismatch
;;         with the expression character, no further causata, except
;;         for a responding with a Boolean "false" sentinel, is
;;         actuated.
;;     
;;     (b) If the expression represents a string, the generated code
;;         probes the source string characters commencing with the
;;         current one for their equality with the expression string.
;;         
;;         Upon the owelty's affimration, the source's position cursor
;;         is advanced to the location in the source immediately
;;         succeeding the matched segment, while concomitantly a Boolean
;;         value of "true" is returned.
;;         
;;         In the case of a mismatch with the expression string, no
;;         further causata, except for a responding with a Boolean
;;         "false", is actuated.
;;   
;;     (c) If the expression represents a "META-Alternative", the
;;         generated code constitutes an OR-combination of the
;;         "META-Alternative" options' produced code fragments, each
;;         such yielded by an invocation of the option "op" in
;;         "compile-expression(op)". Please heed that an empty option
;;         set always fails; this circumstance may be harnessed to
;;         produce a logical contradiction.
;;     
;;     (d) If the expression represents a "META-Evaluation", the
;;         generated code is yielded by simply invoking the contained
;;         form.
;;     
;;     (e) If the expression represents a "META-Repetition", the
;;         generated code constitutes a loop which perpetuates as long
;;         as its contained form "f", in its evaluated guise, obtained
;;         via "compile-expression(f)", yields a generalized boolean
;;         "true" value, with the loop code finally returning a
;;         generalized boolean value of "true" itself.
;;     
;;     (f) If the expression represents a "META-Sequence", the
;;         generated code constitutes an AND-combination of the
;;         "META-Sequence" elements' produced code fragments, each
;;         such yielded by an invocation of the element "elem" in
;;         "compile-expression(elem)". Please heed that an empty
;;         sequence always matches; this circumstance may be harnessed
;;         to produce a logical tautology.
;;     
;;     (g) If the expression represents a "META-Type-Test", the
;;         generated code probes the current source character for its
;;         presence and concomitant compatibility with the type
;;         specifier imposed by the "META-Type-Test".
;;         
;;         Upon this antecedent's satisfaction, the code assigns the
;;         successfully equiparated character to the META object's
;;         target place, advances the source's position cursor to the
;;         next character, and finally returns a Boolean value of
;;         "true".
;;         
;;         In the case of the character's absence or its inconcinnity
;;         with the optated type, no further causata, except for the
;;         responding with a Boolean "false" sentinel, is actuated.
;;     
;;     (h) Any other expression cannot be evaluated, and thus
;;         instigates an error reaction.
;; 
;; --------------------------------------------------------------------
;; 
;; << macro >>
;; match-expression (expression)
;;   Invokes the function "compile-expression(expression)", which in
;;   turn generates and returns a Common Lisp code fragment that probes
;;   the "expression" for its compatibility with the input source's
;;   current state, that is, its contemporaneously selected character
;;   or characters, responding with a generalized boolean "true" value
;;   upon its conformation, otherwise with "false".
;;   
;;   This macro represents the entry point into the META parser, whence
;;   proceed all further causata.
;; 
;; 
;; == A CURSORY LISTING OF THE "COMPILE-EXPRESSION" VARIANTS ==
;; The following discussion's dation shall patefy in a cursory mete of
;; specification concerning the "compile-expression(...)" function
;; variants in response to their arguments' concrete species.
;; 
;; A treatise endowed with enhaused puissance in its epexegetical
;; designment will constitute the subsequent section's intext.
;; 
;; --------------------------------------------------------------------
;; 
;; compile-expression (expected-content : character)
;;   A function which generates the Common Lisp code for testing the
;;   the current input source character against a desired character or
;;   string.
;;   
;;   Upon the equality's confirmation, this code advances beyond the
;;   probed character in the source, while returning a generalized
;;   boolean value of "true".
;;   
;;   If no match could be confirmed, the source's position cursor does
;;   not move, while the generated code delivers a generalized boolean
;;   value of "false".
;;   
;;   This function is utilized by the higher-level "match-expression"
;;   macro, which please see.
;; 
;; --------------------------------------------------------------------
;; 
;; compile-expression (expected-content : string)
;;   A function which generates the Common Lisp code for testing the
;;   the current input source characters, commencing from the current
;;   one, against a desired character or string.
;;   
;;   Upon the equality's confirmation, this code advances beyond the
;;   probed character sequence in the source, while returning a
;;   generalized boolean value of "true".
;;   
;;   If no match could be confirmed, the source's position cursor does
;;   not move, while the generated code delivers a generalized boolean
;;   value of "false".
;;   
;;   This function is utilized by the higher-level "match-expression"
;;   macro, which please see.
;; 
;; --------------------------------------------------------------------
;; 
;; compile-expression (meta : Meta-Alternative)
;;   A function which generates the Common Lisp code for testing several
;;   options for their eligibility with regard to the current input
;;   source state.
;;   
;;   Each option is probed in the specified order, the first
;;   successfully matched specimen's result produces the positive
;;   generalized boolean response, immediately terminating the
;;   compound's perquisition.
;;   
;;   If no option succeeds, a generalized boolean value of "false" is
;;   yielded, signifying a failure.
;;   
;;   An empty option list always fails, producing a logical
;;   contradiction.
;;   
;;   This function is utilized by the higher-level "match-expression"
;;   macro, which please see.
;; 
;; --------------------------------------------------------------------
;; 
;; compile-expression (meta : Meta-Evaluation)
;;   A function which simply evaluates a form and returns its results.
;;   
;;   The evaluated result is construed as a match's determinator, with
;;   a generalized boolean value of "false" serving to signify a
;;   failure, and a "true" response construed as the success' delegate.
;;   
;;   This function is utilized by the higher-level "match-expression"
;;   macro, which please see.
;; 
;; --------------------------------------------------------------------
;; 
;; compile-expression (meta : Meta-Repetition)
;;   A function which generates the Common Lisp code for repeatedly
;;   matching a form, while its "compile-expression(...)" invocation
;;   yields a generalized boolean value of "true".
;;   
;;   This function always returns a Boolean value of "true", regardless
;;   of its successful matches' accompt, thus limining a tantamount to
;;   a "Kleene star" in a regular expression.
;;   
;;   This function is utilized by the higher-level "match-expression"
;;   macro, which please see.
;; 
;; --------------------------------------------------------------------
;; 
;; compile-expression (meta : Meta-Sequence)
;;   A function which generates the Common Lisp code which mandates that
;;   all ensconced expressions match in their specified order.
;;   
;;   In its haecceity's patefaction, the sequence applies an
;;   AND-combination to the comprising forms, each such represented by
;;   their "compile-expression(...)" result in order to contribute
;;   either a success or failure designator.
;;   
;;   If any of the member forms fails, the entire sequence complex
;;   tholes a mismatch's imputation; otherwise, for an enker
;;   satisfaction of sere constituents, the function responds with a
;;   desinent form's return values.
;;   
;;   An empty list of members always succeeds, engendering a logical
;;   tautology's plasmature.
;; 
;; --------------------------------------------------------------------
;; 
;; compile-expression (meta : Meta-Type-Test)
;;   A function which generates the Common Lisp code for testing the
;;   current input source character for its compliance with a specified
;;   type specifier.
;;   
;;   Upon the character eligibility's confirmation, this code fragment
;;   assigns the probed character to the optated target place, advances
;;   to the next character in the source, and returns a generalized
;;   boolean value of "true".
;;   
;;   If no type compliance could be attested, the code fragment neither
;;   engages in an assignment, nor in the source position cursor's
;;   advancement, instead returning a generalized boolean value of
;;   "false".
;;   
;;   This function is utilized by the higher-level "match-expression"
;;   macro, which please see.
;; 
;; 
;; == A DETAILED ACCOUNT ON META'S FUNCTIONS AND MACROS ==
;; The seven subsequent sections' cynosure shall be satisfied in a more
;; liberal and lucid epexegesis' vouchsafement concerning the
;; "compile-expression" variants.
;; 
;; 
;; == "COMPILE-EXPRESSION(CHARACTER)": MATCHING ONE CHARACTER ==
;; Matches the current source character against an expected character.
;; 
;; OPERATIVE DEFINITION
;; --------------------
;; Given a character, "expected-content", a function equiparating with
;; its "compile-expression" causatum may be expressed in the following:
;; 
;; function currentCharacterEquals (expectedContent : character)
;;   if source.currentCharacter = expectedContent then
;;     source.advance()
;;     return true
;;   else
;;     return false
;;   end if
;; end function
;; 
;; DETAILED ELUCIDATION
;; --------------------
;; Generates a Common Lisp code fragment which tests whether the input
;; source's current character matches the "expected-content"
;; character, on confirmation advancing to the next position in the
;; input source and returning a generalized boolean "true" value;
;; otherwise produces "false" without modulation of the input source
;; position cursor.
;; 
;; 
;; == "COMPILE-EXPRESSION(STRING): MATCHING A CHARACTER SEQUENCE ==
;; Matches a substring from the source's current position against an
;; expected character sequence.
;; 
;; OPERATIVE DEFINITION
;; --------------------
;; Given a string, "expected-content", a function equiparating with its
;; "compile-expression" causatum may be expressed in the following:
;; 
;; function currentCharactersEqual (expectedContent : string)
;;   let startPosition <- source.position
;;   for each character c in expectedContent do
;;     if c = source.currentCharacter then
;;       source.advance()
;;     else
;;       source.position <- startPosition
;;       return false
;;     end if
;;     return true
;; end function
;; 
;; DETAILED ELUCIDATION
;; --------------------
;; Generates a Common Lisp code fragment which tests whether the input
;; source's characters, commencing at the inclusive current position
;; into the same, match the "expected-content" string, on confirmation
;; advancing beyond the successfully probed tmema in the input source
;; and returning a generalized boolean "true" value; otherwise
;; produces "false" without modulation of the input source position
;; cursor.
;; 
;; 
;; == "COMPILE-EXPRESSION(META-ALTERNATIVE)": SELECTION FROM OPTIONS ==
;; Succeeds if any of its options matches, returning the first
;; successfully result.
;; 
;; OPERATIVE DEFINITION
;; --------------------
;; Given the "Meta-Alternative" class, compact of the instance field
;; 
;;   options : (list-of lisp-form)
;; 
;; a function equiparating with its "compile-expression" causatum may
;; be expressed in the following code tmema:
;; 
;; function anyFormMatches (options : list<lispForm>)
;;   for each option opt in options do
;;     let compiledResult <- compileExpression(opt)
;;     if compiledResult matches then
;;       return compiledResult
;;     else
;;       return false
;;     end if
;;   end for
;; end form
;; 
;; DETAILED ELUCIDATION
;; --------------------
;; Generates a Common Lisp code fragment which tests the "options",
;; a list of Common Lisp forms, in their specified order for their
;; matching, returning for the first successfully applied member its
;; obtained result, construed as a generalized boolean "true" value.
;; Upon all options' exhaustion without a positive response, a Boolean
;; "false" output is produced.
;; 
;; The thus assembled code establishes an ``or''-combination of the
;; "options", each such represented by the code yielded through its
;; personal "compile-expression(...)" function's invocation.
;; 
;; Please heed that an empty "options" list always fails, engendering
;; a logical contradiction.
;; 
;; 
;; == "COMPILE-EXPRESSION(META-EVALUATION)": EXECUTE A LISP FORM ==
;; Evaluates an arbitrary Common Lisp form, returning its result, with
;; a non-``NIL'' response tantamount to a successful match.
;; 
;; OPERATIVE DEFINITION
;; --------------------
;; Given the "Meta-Evaluation" class, compact of the instance field
;; 
;;   form : lisp-form
;; 
;; a function equiparating with its "compile-expression" causatum may
;; be expressed in the following code tmema:
;; 
;; function evaluateForm (form : lispForm)
;;   let evaluationResult <- evaluate(lispForm)
;;   return evaluationResult.
;; end form
;; 
;; DETAILED ELUCIDATION
;; --------------------
;; Evaluates the communicated "form" and returns its result.
;; 
;; If the executed "form"'s primary return value constitutes a
;; generalized boolean "true" value, the META expression is supputated
;; as successfully matched; a ``NIL'' response, on the other hand,
;; conflates with a Boolean "false", and a subsequent failure.
;; 
;; 
;; == "COMPILE-EXPRESSION(META-REPETITION)": MATCH ZERO OR MORE TIMES ==
;; Always succeeds, matching a specified form zero or more times.
;; 
;; OPERATIVE DEFINITION
;; --------------------
;; Given the "Meta-Repetition" class, compact of the instance field
;; 
;;   form : lisp-form
;; 
;; a function equiparating with its "compile-expression" causatum may
;; be expressed in the following code tmema:
;; 
;; function matchesZeroOrMoreTimes (form : lispForm)
;;   repeat do
;;     compileExpression(form)
;;   end repeat
;;   return true
;; end form
;; 
;; DETAILED ELUCIDATION
;; --------------------
;; Generates a Common Lisp code fragment which matches the ensconced
;; "form" zero or more times, each time invoking the requisite
;; "compile-expression(form)", and perpetuating this cycle until a
;; generalized boolean response of "false" yields; finally, a Boolean
;; value of "true" is returned, regardless of the mountance of
;; successful invocations.
;; 
;; The represented construct limns a perfect owelty to the "Kleene star"
;; in regular expressions.
;; 
;; 
;; == "COMPILE-EXPRESSION(META-SEQUENCE)": MATCH ALL ==
;; Succeeds if all sequence members, in their specified order, succeed.
;; 
;; OPERATIVE DEFINITION
;; --------------------
;; Given the "Meta-Sequence" class, compact of the instance field
;; 
;;   elements : (list-of lisp-form)
;; 
;; a function equiparating with its "compile-expression" causatum may
;; be expressed in the following code tmema:
;; 
;; function allFormsMatch (elements : list<lispForm>)
;;   let lastCompiledResult <- nil
;;   for each element elem in options do
;;     lastCompiledResult <- compileExpression(elem)
;;     if lastCompiledResult does not match then
;;       return false
;;     end if
;;   end for
;;   return lastCompiledResult
;; end form
;; 
;; DETAILED ELUCIDATION
;; --------------------
;; Generates a Common Lisp code fragment which tests the "elements",
;; a list of Common Lisp forms, in their specified order for their
;; matching, succeeding if and only if all members, adhering to this
;; ordonnance, confirm their eligibility, on confirmation returning the
;; desinent form's result, construed as a generalized boolean value.
;; Upon any "element" member's failure, the entire META sequence tholes
;; a rejection, producing a Boolean "false" response.
;; 
;; The thus assembled code establishes an ``and''-combination of the
;; "elements", each such represented by the code yielded through its
;; personal "compile-expression(...)" function's invocation.
;; 
;; Please heed that an empty "elements" list always succeeds,
;; engendering a logical tautology.
;; 
;; 
;; == "COMPILE-EXPRESSION(META-TYPE-TEST)": MATCHING A TYPE ==
;; Succeeds if the source's current character satisfies a type
;; specifier's impositions, in the positive case assigning the probed
;; character to a place, such as a variable.
;; 
;; OPERATIVE DEFINITION
;; --------------------
;; Given the "Meta-Type-Test" class, compact of the instance fields
;; 
;;   expected-type : typeSpecifier
;;   target        : place
;; 
;; a function equiparating with its "compile-expression" causatum may
;; be expressed in the following:
;; 
;; function currentCharacterIsOfType (expectedType : typeSpecifier,
;;                                    target       : place)
;;   if matchesType(source.currentCharacter, expectedType) then
;;     source.advance()
;;     return true
;;   else
;;     return false
;;   end if
;; end function
;; 
;; DETAILED ELUCIDATION
;; --------------------
;; Generates a Common Lisp code fragment which tests whether the
;; input source's current character conforms to the "expected-type",
;; on confirmation storing the just probed character in the place
;; "target", ere advancing the input source's position cursor to the
;; next character, and ultimately returning a generalized boolean
;; "true" value; otherwise produces "false" without the input source
;; position cursor's modulation, or any assignment's involvement.
;; 
;; 
;; == RELATIONSHIPS BETWIXT META FUNCTIONS/MACROS INVOCATIONS ==
;; The ordonnance and principles whose coefficiency governs the META
;; parser application, airted downwards from the "match-expression"
;; macro as the top echelon's interface operation, shall be the alow
;; variation on a UML activity diagram's cynosure, where the following
;; stipulations, thilk act as sepiments in agency from the standard's
;; notions, merit to receive special heed:
;; 
;;   (1) Activities (rectangles) represent functions or macros, bearing
;;       the subsuming species as a stereotype in chevrons aboon the
;;       signature. Please also note the traditional curvature's
;;       deprivation whose expected presence in the UML design furnishes
;;       a proprium of activities as counterdinguished from data
;;       objects, and the same in our case, with its disencumberance
;;       from the latter species of component, ostends a stringently
;;       orthogonal conformation, while yet retaining its agency as an
;;       activity's succedaneum.
;;   
;;   (2) Transitions (arrows) serve to simulate function or macro
;;       invocations.
;;   
;;   (3) Recursive stevenings are unraveled; that is, a reference to a
;;       function or macro already extant at another location in the
;;       diagram, without discrimination of its paregal or modulated
;;       status, will be limned in a separate activity, in lieu of a
;;       transition to the present one.
;; 
;;            (O)
;;             |
;;             V
;; +----------------------+
;; |     << macro >>      |
;; | match-expression (T) |
;; +----------------------+
;;             |
;;             |
;;             V
;; +------------------------+
;; |     << function >>     |
;; | compile-expression (T) |
;; +------------------------+
;;             |
;;             |
;;             V
;;             ^
;;            / \
;;            \ /
;;             v
;;             |
;;             | switch on type of argument "T"
;;             |
;;    +--------+
;;    |
;;    |
;;    |                        +---------------------------------------+
;;    +--[META-Alternative]--> |            << function >>             |
;;    |                        | compile-expression (META-Alternative) |
;;    |                        |                   +                   |
;;    |                        |                   or                  |
;;    |                        +---------------------------------------+
;;    |
;;    |
;;    |                        +---------------------------------------+
;;    +--[META-Evaluation]---->|     execute META evaluation form      |
;;    |                        +---------------------------------------+
;;    |
;;    |
;;    |                        +---------------------------------------+
;;    +--[META-Repetition]---> |            << function >>             |
;;    |                        | compile-expression (META-Repetition)  |
;;    |                        |                   +                   |
;;    |                        |                  loop                 |
;;    |                        +---------------------------------------+
;;    |
;;    |
;;    |                        +---------------------------------------+
;;    +--[META-Sequence]-----> |            << function >>             |
;;    |                        |  compile-expression (META-Sequence)   |
;;    |                        |                   +                   |
;;    |                        |                  and                  |
;;    |                        +---------------------------------------+
;;    |
;;    |
;;    |                        +---------------------------------------+
;;    +--[META-Type-Test]----> |            << function >>             |
;;    |                        |           (typep ... ...)             |
;;    |                        +---------------------------------------+
;;    |
;;    |
;;    |                        +---------------------------------------+
;;    +--[character]---------> |            << function >>             |
;;    |                        |           (char= ... ...)             |
;;    |                        +---------------------------------------+
;;    |
;;    |
;;    |                        +---------------------------------------+
;;    +--[string]------------> |            << function >>             |
;;    |                        |          (string= ...  ...)           |
;;    |                        +---------------------------------------+
;;    |
;;    |
;;    |                        +---------------------------------------+
;;    +--[otherwise]---------> |                 error                 |
;;                             +---------------------------------------+
;;                                                 |
;;                                                 V
;;                                                (X)
;; 
;; 
;; == READER MACROS GENERATE CODE BY CALLBACKS WHEN DETECTING SYMBOLS ==
;; The claviger to the META parser's approximation of regular
;; expressions in the matter of its syntactical conspection is furnished
;; in the septuple accompt of reader macro definitions; whence ensues,
;; by a modulation applied to the Common Lisp environment' syntaxis, the
;; capacitation for a compendious design.
;; 
;; Please recall that one of the aspirations inherent to META maintains
;; its existency in a similacrum to regular expressions as an enhaused
;; syntomy's provenance. The dioristic traditions vauncing from siccan
;; expressions' designment are molded into the malleable Common Lisp
;; syntax by mediation of the aforementioned reader macro
;; infrastructure, to whom the governance over a bespoke lexical
;; analyzation and parsing of the Lisp source code is imparted.
;; 
;; Upon a registered macro character's recognition in the code, the
;; standard Lisp reader's wike experiences an abeyance, instead
;; redirecting the control flow to a callback function affiliated with
;; this instigating symbol whose propagation ceases with the responsible
;; function's cessation. This handler's onus manifests in the generation
;; and returning of a valid piece of Common Lisp code, thilk, as a
;; consequence of the function's conclusion, immediately consigns to the
;; standard Lisp reader's castaldy, evaluation, and execution.
;; 
;; If, as an example adduced, the entity "$" commits to an engagement
;; with a reader macro as a macro character, maintaining a lealty with
;; this approximate forbisen
;; 
;;   (set-macro-character #\$
;;      #'(lambda (stream macro-character)
;;          (declare (type stream    stream))
;;          (declare (type character macro-character))
;;          ;; Return a Common Lisp form or code fragment to evaluate.
;;          ;; One usually reads from the input STREAM in order to
;;          ;; obtain the requisite data for this emprise.
;;      )
;;   )
;; 
;; the result returned by the callback function will be inserted into
;; the respective position in the executing Common Lisp program, in lieu
;; of the "$" character.
;; 
;; 
;; == SEVEN READER MACROS GOVERN THE META EXPRESSIONS GENERATION ==
;; In our META project's particular circumstance, siccan reader macro
;; definition for the symbol "$" may be chosen in this fashion:
;; 
;;   (set-macro-character #\$
;;     #'(lambda (stream macro-character)
;;         (declare (type stream    stream))
;;         (declare (type character macro-character))
;;         (declare (ignore         macro-character))
;;         (let ((form-to-repeat (read stream)))
;;           (declare (type T form-to-repeat))
;;           (the META-Repetition
;;             (make-meta-repetition form-to-repeat)))))
;; 
;; Please heed in the aboon exemplary tmema that the variable
;; "form-to-repeat" constitutes a piece of supererogation: The
;; ``META-Repetition'' instance, produced by adminiculum of the
;; constructor ``make-meta-repetition'', enjoys the homologation of the
;; ``(read stream)'' result's immediate consumption. As a consectary,
;; the principle of owelty with the more detailed solution applies to
;; the definition
;; 
;;   (set-macro-character #\$
;;     #'(lambda (stream macro-character)
;;         (declare (type stream    stream))
;;         (declare (type character macro-character))
;;         (declare (ignore         macro-character))
;;         (the META-Repetition
;;           (make-meta-repetition
;;             (read stream)))))
;; 
;; In the case of the META technique, the reader macros apply themselves
;; to shorthand notations' provisions, everichon from this membership
;; responsible for a specific META expression type's assemblage and
;; instantiation, by which agency the necessity of explicit META object
;; creations is rendered an otiose emprise.
;; 
;; These seven members shall receive a more reified ilk of elucidation:
;; 
;;   ------------------------------------------------------------------
;;   Macro     | Affiliation      | Description
;;   character |                  |
;;   ----------+------------------+------------------------------------
;;   [         | META sequence    | Demarcates a META sequence block's
;;             | (inchoation)     | inchoation; expects zero or more
;;             |                  | forms or META expressions,
;;             |                  | terminating in a "]" token.
;;   ..................................................................
;;   ]         | META sequence    | Demarcates a META sequence block's
;;             | (conclusion)     | conclusion.
;;             |                  |------------------------------------
;;             |                  | Actually constitutes a paregal of
;;             |                  | the standard list terminator ")".
;;   ..................................................................
;;   {         | META alternative | Demarcates a META alternative
;;             | (inchoation)     | block's inchoation; expects zero or
;;             |                  | more forms or META expressions,
;;             |                  | terminating in a "}" token.
;;   ..................................................................
;;   }         | META alternative | Demarcates a META alternative
;;             | (conclusion)     | block's conclusion.
;;             |                  |------------------------------------
;;             |                  | Actually constitutes a paregal of
;;             |                  | the standard list terminator ")".
;;   ..................................................................
;;   $         | META repetition  | Demarcates a META repetition;
;;             |                  | instigates the next form's
;;             |                  | consumption, which might be any
;;             |                  | form or META expression.
;;   ..................................................................
;;   @         | META type test   | Demarcates a META type test;
;;             |                  | instigates a list of two elements'
;;             |                  | consumption in order to define a
;;             |                  | type specifier and an assignment
;;             |                  | target.
;;   ..................................................................
;;   !         | META evaluation  | Demarcates a META evaluation;
;;             |                  | instigates the next form's
;;             |                  | consumption in order to evaluate
;;             |                  | the same.
;;   ------------------------------------------------------------------
;; 
;; 
;; Appendices
;; ==========
;; A certain set of topics' involvement may be delivered to one's
;; apprehension to whom a gravity meted above pure autotelic assay
;; can be assigned; yet no elevation to a plenipotentiary for the
;; intrusion into this treatise's chief body constitutes a thing of
;; vouchsafement. Material of such medioxumous meed shall establish the
;; coming sections' cynosure.
;; 
;; == APPENDIX A: META'S REQUISITES AS DEMANDS TO THE LANGUAGE ==
;; One rationale for the META concept's development in Common Lisp
;; may be discovered in the faculties levied against its implementing
;; programming language, thilk, as a sequela to this Lisp dialect's
;; natural accommodations, conduces the twain's historical alligation.
;; 
;; The set of necessitated competences that a programming language in
;; its desideration of the META technique's implementation per force
;; ought to adduce as the compliance's vouch shall be the following
;; enumeration's subject:
;; 
;;   (1) CODE GENERATION CAPABILITIES
;;       The declaimed diorism of META as a warklume for the
;;       *CONSTRUCTION* of a parser, rather than simply its actuation,
;;       manifests in an approach that generates and assembles the code
;;       in the source language.
;;       
;;       As a consectary, a programming language desiderating this
;;       technique's involvement ought to provide the contingency for
;;       its own code evaluation. The emphasis is empighted on the
;;       output of code, akin to a template with variable segments, as
;;       counterdistinguished from computation results. For instance,
;;       such a productive facility would, for the cause of a printing
;;       behest, respond with an exemplary program tmema
;;         
;;         (print "Hello")
;;       
;;       in lieu of the actual printing of message
;;       
;;         "Hello"
;;       
;;       In an eath and simplified parlance, the requisite is levied
;;       upon functions to return code fragments compatible with the
;;       language itself, admissible for future execution.
;;       
;;       In Common Lisp, this dever befalls the general macro
;;       infrastructure, obtainable via "defmacro" specifications.
;;       
;;       A simplified example, endeictic in its potential and, albeit
;;       didascalic, executable, shall limn the explicated concept.
;;       Please heed that the function ``compile-expression'' forms the
;;       code's cynosure.
;;       
;;         (declaim (type string    *source-string*))
;;         (declaim (type fixnum    *current-position*))
;;         (declaim (type character *current-character*))
;;         
;;         (defparameter *source-string*    "sparrow")
;;         (defparameter *current-position* 0)
;;         
;;         (define-symbol-macro *current-character*
;;           (the character
;;             (char *source-string* *current-position*)))
;;         
;;         ;; Generate and return, but do not yet execute, code which
;;         ;; matches the EXPECTED-CHARACTER against the
;;         ;; *CURRENT-CHARACTER*.
;;         (defun compile-expression (expected-character)
;;           (declare (type character expected-character))
;;           `(the boolean
;;              (when (and (< *current-position*
;;                            (length *source-string*))
;;                         (char= *current-character*
;;                                ,expected-character))
;;                (incf *current-position*)
;;                T)))
;;         
;;         ;; Execute the character matching code requested from the
;;         ;; function "COMPILE-EXPRESSION".
;;         (defmacro match-expression (expression)
;;           (compile-expression expression))
;;       
;;       The function ``compile-expression'' assembles a Common Lisp
;;       code tmema which may be evaluated later on without its
;;       immediate execution; instead delivering the fragment as its
;;       return value. The ``match-expression'' macro accepts the thus
;;       delineated code parcel, evaluates thilk, and thus accompasses
;;       its appertaining causata, in addition to its contingent
;;       resulting outputs.
;;   
;;   (2) INTEGRABLE SYNTAX CUSTOMIZATIONS
;;       The ultimity of its deployment appertains for the META parser
;;       in its services' immediate integration into the amplecting
;;       source code, their actuation's intention communicated via
;;       particular symbols.
;;       
;;       In order to auspiciously pursue this telos, the implementing
;;       programming language's compass ought to homologate the
;;       definition of bespoke syntactical configurations, which
;;       establishes a tantamount to the syntaxis' extension or
;;       modification.
;;       
;;       In the Common Lisp realm, such capacitation is elicitated by
;;       mediation of reader macros, thilk permit the introduction of a
;;       custom design in the standard's stipulations. The consequent
;;       malleability provides for this Lisp dialect's widely propagated
;;       covenableness for the realization of domain-specific language
;;       (DSL) integrations.
;;       
;;       As a forbisen, the code tmema
;;       
;;         (match-expression
;;           $[@(decimal-digit current-character)
;;             !(progn (print current-character) T)])
;;       
;;       demonstrates the reservations of the characters "$", "[", "]",
;;       "@", and "!" for certain objectives, which trigger the
;;       execution of routines implemented by the programmer, that is,
;;       their personally imposed lexical analyzation and parsing
;;       procedures. Destitute of reader macros, these symbols would
;;       introduce the etiologies for errors, being meaningless in the
;;       default Common Lisp syntax.
;; 
;; A veridicous affedavit to the META technique transcription's
;; potential across other environments attests its tendance in the
;; programming language "Dylan" [dylanhackers2024opendylan] for whom a
;; dedicated library, euonymous in its agnomination as "Meta",
;; [dylanhackers2024metalibrary], and accommodated for the particular
;; specimen's propria, tallies among the afforded avails.
;; 
;; == APPENDIX B: META'S DISENCUMBRANCE FROM THE SOURCE OBJECT ==
;; A kenspeckle attribute commorant in META's approach pertains to its
;; disencumberance from the submitted source's designment: The lexical
;; analyzation and parsing stages most commonly expect the received
;; input to subsume into a string or a stream species; META is
;; counterdistinguished in this aspect by its lack of such imposing
;; covenant. Any object admissible to the Common-Lisp-internal
;; evaluation mechanism may be induced into the analyzation process and
;; incorporated into the assemblage stage.
;; 
;; This liberty ensues from the special META expressions' actuations,
;; which, when operated, query their necessitated arguments from the
;; input source, usually by adminiculum of the autochthonous function
;; "read", thilk consumes the subsequent form from the Lisp code and
;; returns a covenable datum in compliance with the Common Lisp
;; standard for its personal detection tier. The thus produced object
;; may register its membership among any conceivable type, for instance,
;; a character, a string, a symbol, or a list.
;; 
;; In a pseudocode diction, Procrustean to all tongues of programming,
;; one would conceive:
;; 
;;   let nextObject <- programStream.read()
;; 
;; In Common Lisp's concrete parlance, a forbisen entalented with owelty
;; limns:
;;   (let ((next-object (read program-stream)))
;;     ;; [...]
;;   )
;; 
;; The contingency of paravaunt interest for these purposes shall be
;; the ostended in the below apercu. No potential for the avail's
;; exhaustion is purported by this listing.
;; 
;;   ------------------------------------------------------------------
;;   Operation | Causatum
;;   ----------+-------------------------------------------------------
;;   read      | Consumes and returns the next Common Lisp object in
;;             | compliance with the language standard's interpretation
;;             | rules. The yielded result may be of any admissible
;;             | type.
;;   ..................................................................
;;   read-char | Consumes and returns the next character.
;;   ..................................................................
;;   read-line | Consumes, commencing from the current position and
;;             | terminating immediately before the nearest following
;;             | linebreak character, or with the input's exhaustion,
;;             | an entire line and returns its string representation.
;;   ------------------------------------------------------------------
;; 
;; --------------------------------------------------------------------
;; 
;; Author: Kaveh Yousefi
;; Date:   2026-12-17
;; 
;; Sources:
;;   [baker:1991:prag]
;;   Henry G. Baker, "Pragmatic Parsing in Common Lisp", January, 1991
;;   URL: "https://archive.ph/wkRh4"
;;   Notes:
;;     - Describes the META parser for Common Lisp.
;;   
;;   [cliki:2020:meta]
;;   The CLiki contributors, "CLiki: Meta", October 24th, 2020
;;   URL: "https://www.cliki.net/META"
;;   Notes:
;;     - Discusses the META parsing technique.
;;     - Provides references to related implementations and libraries.
;;     - These include, among others:
;;       o The original treatise on this subject by Henry G. Baker.
;;         |-> Please see the bibligraphy entry [baker1991prag].
;;       o The "meta" library by Jochen Schmidt and Francois-Rene Rideau
;;         |-> Please see the bibliography entry [schmidt2015meta].
;;       o The "Scribble" library by Francois-Rene Rideau.
;;         |-> Please see the bibliography entry [rideau2023scribble].
;;   
;;   [dylanhackers:2024:opendylan]
;;   Dylan Hackers, "Open Dylan", 2024
;;   URL: "https://opendylan.org/"
;;   Notes:
;;     - Homepage of the "OpenDylan" implementation of the programming
;;       language "Dylan".
;;     - A "META" parser library exists for the same, for which please
;;       consign to your conspectuity the bibliography entry
;;       [dylanhackers2024metalibrary].
;;   
;;   [dylanhackers:2024:metalibrary]
;;   Dylan Hackers, "The Meta Library", 2024
;;   URL: "https://package.opendylan.org/meta/meta.html"
;;   Notes:
;;     - Documentation of the "Meta" library for the programming
;;       language "Dylan".
;;     - This library furnishes an implementation of the "META" parsing
;;       technique adjusted for the Dylan programming language.
;;   
;;   [esolang:2026:XFuck]
;;   The Esolang contributors, "XFuck", November 7th, 2026
;;   URL: "https://esolangs.org/wiki/XFuck"
;;   
;;   [rideau:2023:scribble]
;;   Francois-Rene Rideau,
;;     "Francois-Renc Rideau / scribble - GitLab", October 11th, 2023
;;   URL: "https://gitlab.common-lisp.net/frideau/scribble"
;;   Notes:
;;     - Repository of the external library "Scribble".
;;     - Depends, among others, on the library "meta", an implementation
;;       of Henry G. Baker's META parsing technique, co-authored by the
;;       Scribble project's author themself.
;;   
;;   [schmidt:2015:meta]
;;   Jochen Schmidt, Francois-René Rideau,
;;     "Francois-Rene Rideau / meta - GitLab", May 27th, 2015
;;   URL: "https://gitlab.common-lisp.net/frideau/meta"
;;   Notes:
;;     - Repository of the external library "meta".
;;     - Comprehends, in its project file "meta-src.lisp", an
;;       implementation of Henry G. Baker's META parsing technique.
;;     - Furnishes the foundry for the external library "Scribble",
;;       created by one of the co-authors, "Francois-Rene Rideau".
;;   
;;   [schorre:1964:meta]
;;   D. V. Schorre,
;;     "META II: A Syntax-Oriented Compiler Writing Language", 1964
;;   URL: "https://dl.acm.org/doi/pdf/10.1145/800257.808896"
;;   Notes:
;;     - Furnishes the original description of the META parsing
;;       technique.
;;   
;;   [stackoverflow:2015:q32297292]
;;   The Stack Overflow contributors,
;;     'Is there any "switch case" in UML use-case specification?',
;;     August 30th, 2015
;;   URL: "https://stackoverflow.com/questions/32297292/
;;         is-there-any-switch-case-in-uml-use-case-specification"
;;   Notes:
;;     - Demonstrates the visualization of switch-case constructs in
;;       a UML activity diagram.
;;   
;;   [stackoverflow:2017:q46955170]
;;   The Stack Overflow contributors,
;;     "Easy way to create string-stream from file-stream",
;;     October 26th, 2017
;;   URL: "https://stackoverflow.com/questions/46955170/
;;         easy-way-to-create-string-stream-from-file-stream"
;;   Notes:
;;     - Describes the usage of the "meta-sexp" package for parsing.
;;     - This offers a parser generator using LL(1) grammars in
;;       conjunction with S-expressions.
;;     - The parser is based on the META language described by
;;       Henry G. Baker.
;;   
;;   [yazici:2017:metasexp]
;;   Volkan Yazici,
;;     "GitHub - vy/meta-sexp: A META parser generator using LL(1)
;;      grammars with s-expressions.",
;;     October 30th, 2017
;;   URL: "https://github.com/vy/meta-sexp"
;;   Notes:
;;     - GitHub page of the Common Lisp library "meta-sexp".
;;     - This offers a parser generator using LL(1) grammars in
;;       conjunction with S-expressions.
;;     - The parser is based on the META language described by
;;       Henry G. Baker.
;;   
;;   [yellowrabbit:2016:lisptoy1dom]
;;   Yellow Rabbit, "DOM and the First Nodes of the Document",
;;     May 7th, 2016
;;   URL: "https://yrabbit.github.io/blog/2016/lisp-toy-web-engine/"
;;   Notes:
;;     - Describes the META parser.
;;     - Applies the META parser concept to the parsing of HTML.
;;     - Describes the modeling of HTML elements as object in
;;       Common Lisp.
;;   
;;   [yellowrabbit:2016:lisptoy2metaparser]
;;   Yellow Rabbit, "META Parser - Classical Parsing System",
;;     May 22nd, 2016
;;   URL: "https://yrabbit.github.io/blog/2016/
;;         lisp-toy-web-parsing-meta/"
;;   Notes:
;;     - Describes the META parser.
;;     - Applies the META parser concept to the parsing of HTML.
;;   
;;   [yellowrabbit:2016:lisptoy3htmltext]
;;   Yellow Rabbit, "HTML Grammar in the Very First Approximation",
;;     May 25th, 2016
;;   URL: "https://yrabbit.github.io/blog/2016/lisp-toy-web-parse-text/"
;;   Notes:
;;     - Describes the META parser.
;;     - Applies the META parser concept to the parsing of HTML.
;;     - Cynosure: the parsing of HTML "text" elements.
;;   
;;   [yellowrabbit:2016:lisptoy4comments]
;;   Yellow Rabbit,
;;     "Comments as the Second Most Important HTML Element",
;;     May 31st, 2016
;;   URL: "https://yrabbit.github.io/blog/2016/
;;         lisp-toy-web-parse-comment/"
;;   Notes:
;;     - Describes the META parser.
;;     - Applies the META parser concept to the parsing of HTML
;;       comments.
;;   
;;   [yellowrabbit:2016:lisptoy5elements]
;;   Yellow Rabbit, "Parse the Complex Element", June 2nd, 2016
;;   URL: "https://yrabbit.github.io/blog/2016/
;;         lisp-toy-web-parse-element/"
;;   Notes:
;;     - Describes the META parser.
;;     - Applies the META parser concept to the parsing of HTML
;;       elements.
;; 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the type operations.                       -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defmacro define-a-type-which-satisfies
    (type-name (candidate-name &rest lambda-list)
     &body body)
  "Defines a derived type founded upon the ``satisfies'' type specifier,
   its agnomination's fons et origo patefied in the TYPE-NAME, its
   formal arguments constituting the LAMBDA-LIST's verbatim dation,
   while the object of the probing may is recluded to an adit under the
   CANDIDATE-NAME, executing the BODY forms, with the desinent form's
   primary return value furnishing the docimasy's conclusion: a
   \"generalized boolean\" \"true\" value entertains its construe as the
   candidate's conformation with the thus imposed predicate, whereas a
   \"false\" response apprizes about its rejection.
   ---
   The first BODY form, upon its resolution to a string object,
   experiences the imputation's adhibition to specify the type
   definition's documentation string, and is reappropriated for this
   exact purpose."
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
;; -- Implementation of the bespoke types.                         -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-a-type-which-satisfies list-of
    (candidate
     &optional (element-type '*))
  "The ``list-of'' type defines a list the componency of whom is edified
   upon an accompt tallying zero or more members, each such subsuming
   into the ELEMENT-TYPE, defaulting to the generic sentinel ``*''."
  (and
    (listp candidate)
    (or
      (eq element-type '*)
      (loop
        for    current-element of-type T in (the list candidate)
        always (typep current-element element-type)))))

;;; -------------------------------------------------------

(define-a-type-which-satisfies hash-table-of
    (candidate
     &optional (key-type '*)
               (value-type '*))
  "The ``hash-table-of'' type defines a hash table founded upon an
   arbitrary mountance of entries, each key partaking in such adheres to
   the KEY-TYPE and alligates with a value subsuming into the
   VALUE-TYPE, for both is imposed the generic sentinel ``*'' as the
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

(deftype operator ()
  "The ``operator'' type enumerates the recognized XFuck instruction
   kinds."
  '(member
    :output
    :input
    :jump-forward
    :jump-back
    :start-if
    :end-if
    :move-right
    :move-left
    :increment
    :decrement))

;;; -------------------------------------------------------

(deftype instruction ()
  "The ``instruction'' type defines a parsed XFuck instruction as a
   jumelle whose conformation ensues from the instruction identifier
   and an optional argument, the former's patefaction constitutes an
   ``operator'' membership's contribution, while the latter's
   accoutrement is entertained by an unsigned integer object."
  '(cons operator (integer 0 *)))

;;; -------------------------------------------------------

(deftype xfuck-program ()
  "The ``xfuck-program'' type defines an interpretable XFuck program as
   a one-dimensional simple array of ``instruction'' members, the
   accompt of whose cardinality wists of no impositions."
  '(simple-array instruction (*)))

;;; -------------------------------------------------------

(deftype jump-table ()
  "The ``jump-table'' type defines a bidirectional vinculum atwixen the
   matching iterance and conditional jump instructions in a parsed
   XFuck program, mediated by adminiculum of their zero-based positions
   into the respective instruction sequence, and patified via a hash
   table, the keys of values of which both are assigned ``fixnum'' index
   designators."
  '(hash-table-of fixnum fixnum))

;;; -------------------------------------------------------

(deftype octet ()
  "The ``octet'' type defines an unsigned byte compact of eight (8)
   attiguous bits, its gamut covering the closed integer interval of
   [0, 255]."
  '(unsigned-byte 8))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the bespoke condition types.               -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-condition Illegal-Argument-Error (error)
  ((offending-argument
    :initarg       :offending-argument
    :initform      (error "No offending argument has been ~
                           communicated.")
    :reader        illegal-argument-error-offending-argument
    :type          integer
    :documentation "The value whose employment as an instruction operand
                    has instigated this erroneous circumstance."))
  (:report
    (lambda (condition stream)
      (declare (type Illegal-Argument-Error condition))
      (declare (type stream                 stream))
      (format stream
        "A positive integer number has been expected, but instead ~
         the value ~d was committed."
        (illegal-argument-error-offending-argument condition))
      (values)))
  (:documentation
    "The ``Illegal-Argument-Error'' condition type serves in the
     apprizal about an anomalous situation whose etiology is located
     in the attempt to employ an invalid operand for an instruction."))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the logical operations.                    -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun convert-into-a-boolean-value (object)
  "Interprets the OBJECT in its ministry as a \"generalized boolean\"
   and returns a veridicous Boolean paregal thereof, producing for a
   non-``NIL'' input a ``boolean'' value of ``T''; otherwise, for a
   ``NIL'' OBJECT, responds with ``NIL'' itself."
  (declare (type T object))
  (the boolean
    (not (null object))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the META parser source.                    -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type simple-string *source-code*))
(declaim (type fixnum        *current-position*))
(declaim (type character     *current-character*))
(declaim (type boolean       *more-characters-follow-p*))

;;; -------------------------------------------------------

(defparameter *source-code* ""
  "The piece of XFuck source code to analyze and parse.")

(defparameter *current-position* 0
  "The index of the currently processed character in the
   ``*source-code*''.")

(define-symbol-macro *current-character*
  (the character
    (schar *source-code* *current-position*)))

(define-symbol-macro *more-characters-follow-p*
  (the boolean
    (convert-into-a-boolean-value
      (array-in-bounds-p *source-code* *current-position*))))

;;; -------------------------------------------------------

(defun set-the-source-code (new-source)
  "Sets the ``*source-code*'' to the NEW-SOURCE, resets the META
   parser's state, and returns no value."
  (declare (type string new-source))
  (psetf
    *source-code*      (coerce new-source 'simple-string)
    *current-position* 0)
  (values))

;;; -------------------------------------------------------

(defun current-character-equals-p (expected-character)
  "Determines whether further characters remain in the ``*source-code*''
   and, upon this status' verification, whether the currently selected
   character equals the EXPECTED-CHARACTER, returning on confirmation a
   ``boolean'' value of ``T'', otherwise ``NIL''."
  (declare (type character expected-character))
  (the boolean
    (convert-into-a-boolean-value
      (and *more-characters-follow-p*
        (char= *current-character* expected-character)))))

;;; -------------------------------------------------------

(defun current-characters-equal-p (expected-string)
  "Determines whether the substring desumed from the ``*source-code*''
   and commencing with the inclusive current character replicates the
   EXPECTED-STRING, returning on confirmation a ``boolean'' value of
   ``T'', otherwise ``NIL''."
  (declare (type string expected-string))
  (the boolean
    (convert-into-a-boolean-value
      (string= *source-code* expected-string
        :start1 *current-position*
        :end1   (min (+ *current-position*
                        (length expected-string))
                     (length *source-code*))))))

;;; -------------------------------------------------------

(defun current-character-satisfies-p (predicate)
  "Determines whether further characters remain in the ``*source-code*''
   and, upon this status' verification, whether the currently selected
   character satisfies the PREDICATE, returning on confirmation a
   ``boolean'' value of ``T'', otherwise ``NIL''.
   ---
   The PREDICATE function is obliged to comply with the following
   signature:
     lambda (current-character) => matches-p
   where CURRENT-CHARACTER represents the probed current character from
   the source, and MATCHES-P furnishes a \"generalized boolean\" which
   either resolves to \"true\" for the docimasy's confirmation, or to
   \"false\" for its rejection."
  (declare (type (function (character) *) predicate))
  (the boolean
    (convert-into-a-boolean-value
      (and *more-characters-follow-p*
        (funcall predicate *current-character*)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the META expression classes.               -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defstruct META-Expression
  "The ``META-Expression'' interface enstates a common foundry
   entreparted by all classes desiderative in the modeling of a META
   expression.")

;;; -------------------------------------------------------

(defstruct (META-Alternative
  (:include     META-Expression)
  (:constructor make-a-meta-alternative (options)))
  "The ``META-Alternative'' class serves in the accoutrement of a META
   expression the firmament of whom is established in the capacitation
   of alternative expressions as options imposing the homologated
   predicates, and which succeeds if at least one such option matches."
  (options (error "No options have been specified.")
           :type      (list-of T)
           :read-only NIL))

;;; -------------------------------------------------------

(defstruct (META-Evaluation
  (:include     META-Expression)
  (:constructor make-a-meta-evaluation (form)))
  "The ``META-Evaluation'' class serves in the accoutrement of a META
   expression the firmament of whom is enstated in the simple evaluation
   of its ensconced form."
  (form (error "No form to evaluate has been specified.")
        :type      T
        :read-only T))

;;; -------------------------------------------------------

(defstruct (META-Repetition
  (:include     META-Expression)
  (:constructor make-a-meta-repetition (form)))
  "The ``META-Repetition'' class serves in the accoutrement of a META
   expression the firmament of whom is edified upon a form's repeated
   execution until its compilation result fails, and which itself always
   succeeds, matching the form zero or more times."
  (form (error "No form to repeat has been specified.")
        :type      T
        :read-only T))

;;; -------------------------------------------------------

(defstruct (META-Sequence
  (:include     META-Expression)
  (:constructor make-a-meta-sequence (forms)))
  "The ``META-Sequence'' class serves in the accoutrement of a META
   expression the firmament of whom is dedicated to the matching of a
   catena of forms, everichon among these is required to succeed in the
   given ordonnance in order for the entirety to be considered a match."
  (forms (error "No sequence of forms has been specified.")
         :type      (list-of T)
         :read-only T))

;;; -------------------------------------------------------

(defstruct (META-Type-Test
  (:include     META-Expression)
  (:constructor make-a-meta-type-test (antecedent receiving-place)))
  "The ``META-Type-Test'' class serves in the accoutrement of a META
   expression the firmament of whom is established upon the processed
   source string's current character with a specified predicate
   function, and which, upon its compatibility, perges to the next
   position in source, concomitantly, if so optated, preceded by the
   assignment of the matched character to a receiving place."
  (antecedent      (error "No character predicate has been specified.")
                   :type      T
                   :read-only T)
  (receiving-place (error "No receiving place has been specified.")
                   :type      T
                   :read-only T))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the expression compilation operations.     -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defgeneric compile-the-expression (expression)
  (:documentation
    "Evaluates the EXPRESSION and returns a Common Lisp code tmema
     covenable for the represented dever's fulfilment."))

;;; -------------------------------------------------------

(defmethod compile-the-expression ((character character))
  "Generates and returns Common Lisp code tmema which juxtaposes the
   CHARACTER and the ``*source-code*'' string's current character, and
   which, upon their owelty's ascertainment, perges to the next position
   in the ``*source-code*'', and concomitantly returns the ``boolean''
   value ``T''; otherwise, for a discrepancy's affliction, the thus
   generated code retains the current position into the source and
   returns ``NIL''."
  (declare (type character character))
  `(the boolean
     (when (current-character-equals-p ,character)
       (incf *current-position*)
       T)))

;;; -------------------------------------------------------

(defmethod compile-the-expression ((characters string))
  "Generates and returns a Common Lisp code tmema which juxtaposes the
   CHARACTERS with the equinumerant substring commencing at the
   inclusive current position into the ``*source-code*'', and which,
   upon their owelty ascertainment, perges ayond the matched parcel in
   the ``*source-code*'', concomitantly returning the ``boolean'' value
   of ``T''; otherwise, the thus generated code retains the current
   position into the source and returns ``NIL''."
  (declare (type string characters))
  (let ((evaluated-characters (gensym)))
    (declare (type symbol evaluated-characters))
    `(the boolean
       (let ((,evaluated-characters ,characters))
         (declare (type string ,evaluated-characters))
         (when (current-characters-equal-p ,evaluated-characters)
           (incf *current-position*
             (length ,evaluated-characters)))))))

;;; -------------------------------------------------------

(defmethod compile-the-expression ((alternative META-Alternative))
  "Generates and returns a Common Lisp code tmema which succeeds if any
   of its META ALTERNATIVE options match, their docimasy probed seriatim
   by the membership's conformation, and which, upon success, returns
   the matching expression's compiled result; otherwise, the thus
   generated code returns ``NIL''."
  (declare (type META-Alternative alternative))
  `(the T
     (or
       ,@(mapcar #'compile-the-expression
           (meta-alternative-options alternative)))))

;;; -------------------------------------------------------

(defmethod compile-the-expression ((evaluation META-Evaluation))
  "Evaluates the form ensconed in the META EVALUATION and returns its
   result."
  (declare (type META-Evaluation evaluation))
  (the T
    (meta-evaluation-form evaluation)))

;;; -------------------------------------------------------

(defmethod compile-the-expression ((repetition META-Repetition))
  "Generates and returns a Common Lisp code tmema which always succeeds,
   repeatedly executing the META REPETITION's ensconced form until the
   same evaluates to ``NIL'', and finally returns the ``boolean'' value
   ``T''."
  (declare (type META-Repetition repetition))
  `(the boolean
     (loop
       while
         ,(compile-the-expression
            (meta-repetition-form repetition))
       finally
         (return T))))

;;; -------------------------------------------------------

(defmethod compile-the-expression ((sequence META-Sequence))
  "Generates and returns a Common Lisp code tmema which succeeds if all
   of the META SEQUENCE's form, in their specified ordonnance, match,
   finally returning a ``boolean'' value of ``T''; otherwise, for any
   member's mismatch, the thus generated code returns ``NIL''."
  (declare (type META-Sequence sequence))
  `(the T
     (and
       ,@(mapcar #'compile-the-expression
           (meta-sequence-forms sequence)))))

;;; -------------------------------------------------------

(defmethod compile-the-expression ((test META-Type-Test))
  "Generates and returns Common Lisp code tmema which invokes the
   ``*source-code*'' string's current character as the argument to the
   META type TEST's callback function, and which, upon the antecedent's
   ascertainment, perges to the next position in the ``*source-code*'',
   concomitantly assigning, if a place is specified, the successfully
   probed character to the TEST's destination, and in its ultimity
   returns the ``boolean'' value ``T''; otherwise, for an
   incompatibility's affliction with the prdicate, the thus generated
   code retains the current position into the source and returns
   ``NIL''."
  (declare (type META-Type-Test test))
  `(the boolean
     (when (current-character-satisfies-P
             #',(meta-type-test-antecedent test))
       ,(when (meta-type-test-receiving-place test)
          `(setf ,(meta-type-test-receiving-place test)
                 *current-character*))
       (incf *current-position*)
       T)))

;;; -------------------------------------------------------

(defmacro match-the-expression (expression)
  "Matches the EXPRESSION against the ``*source-code*'', commencing at
   the current position into the same, and returns the desinent
   EXPRESSION form's results, with a \"generalized boolean\" value of
   \"true\" assigned the construe as the success' affirmation; while a
   \"false\", or ``NIL'', response serves in the failure's
   signification."
  (the T
    (compile-the-expression expression)))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Registration of the reader macros.                           -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(set-macro-character #\{
  #'(lambda (stream macro-character)
      (declare (type stream    stream))
      (declare (type character macro-character))
      (declare (ignore         macro-character))
      (the META-Alternative
        (make-a-meta-alternative
          (read-delimited-list #\} stream)))))

;;; -------------------------------------------------------

(set-macro-character #\[
  #'(lambda (stream macro-character)
      (declare (type stream    stream))
      (declare (type character macro-character))
      (declare (ignore         macro-character))
      (the META-Sequence
        (make-a-meta-sequence
          (read-delimited-list #\] stream)))))

;;; -------------------------------------------------------

(set-macro-character #\@
  #'(lambda (stream macro-character)
      (declare (type stream    stream))
      (declare (type character macro-character))
      (declare (ignore         macro-character))
      (the META-Type-Test
        (destructuring-bind (antecedent &optional (receiving-place NIL))
            (read stream)
          (declare (type T antecedent))
          (declare (type T receiving-place))
          (make-a-meta-type-test antecedent receiving-place)))))

;;; -------------------------------------------------------

(set-macro-character #\$
  #'(lambda (stream macro-character)
      (declare (type stream    stream))
      (declare (type character macro-character))
      (declare (ignorable      macro-character))
      (the META-Repetition
        (make-a-meta-repetition
          (read stream)))))

;;; -------------------------------------------------------

(set-macro-character #\!
  #'(lambda (stream macro-character)
      (declare (type stream    stream))
      (declare (type character macro-character))
      (declare (ignorable      macro-character))
      (the META-Evaluation
        (make-a-meta-evaluation
          (read stream)))))

;;; -------------------------------------------------------

(set-macro-character #\}
  (get-macro-character #\)))

;;; -------------------------------------------------------

(set-macro-character #\]
  (get-macro-character #\)))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the program operations.                    -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun assemble-an-xfuck-program (instructions)
  "Creates and returns a fresh one-dimensional simple array of
   comprehending the INSTRUCTIONS."
  (declare (type (list-of instruction) instructions))
  (the xfuck-program
    (coerce instructions
      '(simple-array instruction (*)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the character operations.                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(declaim (type (simple-base-string 22) +IDENTIFIERS+))

;;; -------------------------------------------------------

(defconstant +IDENTIFIERS+
  (coerce ".,[]{}()><+-0123456789" 'simple-base-string)
  "Enumerates the 22 operative XFuck symbols in a simple base string.")

;;; -------------------------------------------------------

(defun nop-character-p (candidate)
  "Determines whether the CANDIDATE represents a no-operation character,
   returning on confirmation a ``boolean'' value of ``T'', otherwise
   ``NIL''."
  (declare (type character candidate))
  (the boolean
    (not
      (find candidate +IDENTIFIERS+ :test #'char=))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the domain-specific parser.                -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun skip-nop-characters ()
  "Commencing from the inclusive current position into the
   ``*source-code*'', consumes zero or more no-operation characters and
   returns the ``boolean'' value ``T''; in corollary always succeeding."
  (the boolean
    (match-the-expression $@(nop-character-p))))

;;; -------------------------------------------------------

(defun ascertain-that-the-integer-is-positive (candidate)
  "Determines whether the CANDIDATE represents a strictly positive
   integer number, returning on confirmation the same; otherwise an
   error of an unspecified type is signaled."
  (declare (type integer candidate))
  (the (integer 1 *)
    (if (plusp candidate)
      candidate
      (error 'Illegal-Argument-Error :offending-argument candidate))))

;;; -------------------------------------------------------

(defun parse-an-unsigned-integer-number ()
  "Commencing from the inclusive current position into the
   ``*source-code*'', consumes an unsigned integer number compact of
   one or more decimal digits and returns the resulting numeric object.
   ---
   If the thus obtained datum does not represent a positive integer
   number, an error of an unspecified type is signaled."
  (the (integer 1 *)
    (ascertain-that-the-integer-is-positive
      (parse-integer
        (with-output-to-string (digits)
          (declare (type string-stream digits))
          (let ((current-digit NIL))
            (declare (type (or null standard-char) current-digit))
            (match-the-expression
              [[@(digit-char-p  current-digit)
                !(write-char    current-digit digits)]
               $[@(digit-char-p current-digit)
                 !(write-char   current-digit digits)]])))))))

;;; -------------------------------------------------------

(defun parse-a-compound-command (command-type)
  "Attempts to parse a compound command, expected to be instigated by an
   opening parenthesis (\"(\"), which has already been consumed, and
   returns a fresh instruction representation as twyfold componency
   affiliating the COMMAND-TYPE with the parsed unsigned integer value."
  (declare (type operator command-type))
  (the instruction
    (cons command-type
      (prog2
        (skip-nop-characters)
        (parse-an-unsigned-integer-number)
        (skip-nop-characters)
        (match-the-expression
          { #\)
            !(error
              "An compound command's closing parenthesis could not ~
               be detected at the position ~d."
              *current-position*) } )))))

;;; -------------------------------------------------------

(defun parse-the-xfuck-code (code)
  "Parses the piece of XFuck source CODE and returns a fresh
   one-dimensional simple array comprehending its entailed
   instructions."
  (declare (type string code))
  (set-the-source-code code)
  (the xfuck-program
    (assemble-an-xfuck-program
      (let ((instructions NIL))
        (declare (type (list-of instruction) instructions))
        (or
          (and
            (match-the-expression
              $[ !(skip-nop-characters)
                 {
                   [ #\[ !(push (cons :jump-forward 0) instructions) ]
                   [ #\] !(push (cons :jump-back    0) instructions) ]
                   [ #\. !(push (cons :output       0) instructions) ]
                   [ #\, !(push (cons :input        0) instructions) ]
                   [ #\{ !(push (cons :start-if     0) instructions) ]
                   [ #\} !(push (cons :end-if       0) instructions) ]
                   [ #\(
                     [ !(skip-nop-characters)
                       { [ #\> !(push
                                  (parse-a-compound-command :move-right)
                                  instructions) ]
                         [ #\< !(push
                                  (parse-a-compound-command :move-left)
                                  instructions) ]
                         [ #\+ !(push
                                  (parse-a-compound-command :increment)
                                  instructions) ]
                         [ #\- !(push
                                  (parse-a-compound-command :decrement)
                                  instructions) ]
                         !(error
                            "An unrecognized compound command ~
                             identifier has been encountered at the ~
                             position ~d: \"~c\"."
                            *current-position*
                            *current-character*) } ] ]
                   [ #\) !(error
                            "The token \")\", encountered at the ~
                             position ~d, may not occur on its own."
                            *current-position*) ]
                   {} } ] )
            (not *more-characters-follow-p*))
          (error
            "The source code was expected to be terminated, but ~
             instead the character \"~c\" has been encountered at the ~
             position ~d."
            *current-character*
            *current-position*))
        (nreverse instructions)))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the jump table operations.                 -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun contex-the-jump-points
    (program
     start-operator
     terminal-operator
     table)
  "Alligates the matching jump points designated by the START-OPERATOR
   as the instigating instruction and the TERMINAL-OPERATOR as the
   concluding moeity, stores their zero-based indices into the XFuck
   PROGRAM in the jump TABLE, and returns the modified TABLE."
  (declare (type xfuck-program program))
  (declare (type operator      start-operator))
  (declare (type operator      terminal-operator))
  (declare (type jump-table    table))
  (the jump-table
    (let ((start-points NIL))
      (declare (type (list-of fixnum) start-points))
      (loop
        for current-instruction of-type instruction across program
        and current-position    of-type fixnum from 0 by 1
        if (eq (car current-instruction) start-operator) do
          (push current-position start-points)
        else if (eq (car current-instruction) terminal-operator) do
          (if start-points
            (let ((start-point    (pop start-points))
                  (terminal-point current-position))
              (declare (type fixnum start-point))
              (declare (type fixnum terminal-point))
              (psetf
                (gethash start-point    table) terminal-point
                (gethash terminal-point table) start-point))
            (error
              "No matching start operator has been detected for the ~
               terminal operator ~s."
              terminal-operator))
        end
        finally
          (if start-points
            (format T
              "A mountenance of ~d start oprators ~s could not be ~
               matched."
              (length start-points)
              start-operator)
            (return table))))))

;;; -------------------------------------------------------

(defun build-the-jump-table-for (program)
  "Creates and returns a fresh jump table dedicated the XFuck PROGRAM
   jump points' castaldy by mediation of their zero-based positions into
   the same."
  (declare (type xfuck-program program))
  (the jump-table
    (contex-the-jump-points program :jump-forward :jump-back
      (contex-the-jump-points program :start-if :end-if
        (make-hash-table :test #'eql)))))

;;; -------------------------------------------------------

(defun locate-the-jump-destination (table point-of-departure)
  "Returns the zero-based position of the destination affiliated with
   the POINT-OF-DEPARTURE in the jump TABLE; or, upon its
   disrespondency, signals an error of an unspecified type."
  (declare (type jump-table table))
  (declare (type fixnum     point-of-departure))
  (the fixnum
    (or
      (gethash point-of-departure table)
      (error "No destination point is affiliated with the position ~d."
        point-of-departure))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the memory tape.                           -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defclass Tape ()
  ((cells
    :initform      (make-hash-table :test #'eql)
    :type          (hash-table-of integer octet)
    :documentation "The tape cells as a sparse vector of unsigned byte
                    values, realized as a hash table, the keys of which
                    specify the indices, engaged in vincula with the
                    byte values.")
   (pointer
    :initform      0
    :type          integer
    :documentation "The cell pointer, a gressible reference which at
                    any point during the tape's existency designated the
                    currently selected cell as the aefauld entity
                    entalented with amenability to perquisitions and
                    modulations, and which, in this implementation,
                    stores the active cell's key into the CELLS hash
                    table."))
  (:documentation
    "The ``Tape'' class applies itself to the wike of a memory tape's
     furnishment, the compass of its diorism a bilaterally dispansion of
     unsigned byte-valued cells, without mears in the accompt along both
     lateralities, upon which a motile \"cell pointer\" operates in
     order to designate at any instant the currently active unit, the
     sole member vouchsafed an amenability to perquisitions and
     alterations."))

;;; -------------------------------------------------------

(defun prepare-a-pristine-tape ()
  "Creates and returns a fresh ``Tape'' which at its inchoacy ostends
   the default configuration of enkerly zero-valued cells."
  (the Tape
    (make-instance 'Tape)))

;;; -------------------------------------------------------

(defun current-cell-value (tape)
  "Returns the currently selected TAPE cell's unsigned byte content."
  (declare (type Tape tape))
  (the octet
    (with-slots (cells pointer) tape
      (declare (type (hash-table-of integer octet) cells))
      (declare (type integer                       pointer))
      (gethash pointer cells 0))))

;;; -------------------------------------------------------

(defun (setf current-cell-value) (new-value tape)
  "Stores the NEW-VALUE in the TAPE's currently selected cell,
   contingently preceded by a wrapping around into the admissible
   unsigned byte range [0, 255], and returns no value."
  (declare (type integer new-value))
  (declare (type Tape    tape))
  (with-slots (cells pointer) tape
    (declare (type (hash-table-of integer octet) cells))
    (declare (type integer                       pointer))
    (setf (gethash pointer cells 0) new-value))
  (values))

;;; -------------------------------------------------------

(defun current-cell-contains-zero-p (tape)
  "Determines whether the TAPE's currently selected cell contains the
   number zero (0), returning on confirmation a ``boolean'' value of
   ``T'', otherwise ``NIL''."
  (declare (type Tape tape))
  (the boolean
    (convert-into-a-boolean-value
      (zerop
        (current-cell-value tape)))))

;;; -------------------------------------------------------

(defun move-the-cell-pointer-left (tape offset)
  "Translates the TAPE's cell pointer by the OFFSET in a dextrosinistral
   airt and returns no value."
  (declare (type Tape          tape))
  (declare (type (integer 1 *) offset))
  (decf (slot-value tape 'pointer) offset)
  (values))

;;; -------------------------------------------------------

(defun move-the-cell-pointer-right (tape offset)
  "Translates the TAPE's cell pointer by the OFFSET in a sinistrodextral
   air and returns no value."
  (declare (type Tape          tape))
  (declare (type (integer 1 *) offset))
  (incf (slot-value tape 'pointer) offset)
  (values))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Implementation of the interpreter.                           -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun execute-the-xfuck-program (program)
  "Executes the XFuck PROGRAM and returns no value."
  (declare (type xfuck-program program))
  (let ((ip         0)
        (jump-table (build-the-jump-table-for program))
        (tape       (prepare-a-pristine-tape)))
    (declare (type fixnum     ip))
    (declare (type jump-table jump-table))
    (declare (type Tape       tape))
    (loop while (< ip (length program)) do
      (destructuring-bind (operator . argument)
          (aref program ip)
        (declare (type operator      operator))
        (declare (type (integer 0 *) argument))
        (case operator
          ;; Input and output intercourse:
          (:output
            (format T "~c"
              (code-char
                (current-cell-value tape)))
            (finish-output))
          (:input
            (format T "~&>> ")
            (finish-output)
            (setf (current-cell-value tape)
              (char-code
                (read-char NIL NIL
                  (code-char 0))))
            (clear-input))
          
          ;; Iterance:
          (:jump-forward
            (when (current-cell-contains-zero-p tape)
              (setf ip
                (locate-the-jump-destination jump-table ip))))
          (:jump-back
            (unless (current-cell-contains-zero-p tape)
              (setf ip
                (locate-the-jump-destination jump-table ip))))
          
          ;; Conditional:
          (:start-if
            (unless (current-cell-contains-zero-p tape)
              (setf ip
                (locate-the-jump-destination jump-table ip))))
          (:end-if
            NIL)
          
          ;; Tape management:
          (:move-right
            (move-the-cell-pointer-right tape argument))
          (:move-left
            (move-the-cell-pointer-left tape argument))
          
          ;; Arithmetics:
          (:increment
            (incf (current-cell-value tape) argument))
          (:decrement
            (decf (current-cell-value tape) argument))
          
          ;; Invalid instruction:
          (otherwise
            (error "The operator ~s is not recognized." operator))))
      (incf ip)))
  (values))

;;; -------------------------------------------------------

(defun execute-the-xfuck-code (code)
  "Interprets the piece of XFuck source CODE and returns no value."
  (declare (type string code))
  (execute-the-xfuck-program
    (parse-the-xfuck-code code))
  (values))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; -- Test cases.                                                  -- ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Print the message "Hello, World!" to the standard output conduit.
(execute-the-xfuck-code
  "(+72).
   [(-1)](+101).
   [(-1)](+108).
   [(-1)](+108).
   [(-1)](+111).
   [(-1)](+44).
   [(-1)](+32).
   [(-1)](+87).
   [(-1)](+111).
   [(-1)](+114).
   [(-1)](+108).
   [(-1)](+100).
   [(-1)](+33).
   [(-1)]")

;;; -------------------------------------------------------

;; XKCD random number: Print the number 4.
(execute-the-xfuck-code "(+52).")

;;; -------------------------------------------------------

;; Truth-machine.
(execute-the-xfuck-code ",(-48){(+48).(-48)}[(+48).(-48)]")

;;; -------------------------------------------------------

;; Cat program which operates in an olamic mode.
(execute-the-xfuck-code ",[.,]")
