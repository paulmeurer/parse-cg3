;; -*- Mode: lisp; Syntax: ansi-common-lisp; Package: PARSE; Base: 10 -*-

;;;; ====================================================================
;;;; parse-abk.lisp — Abkhaz language support
;;;; ====================================================================
;;;;
;;;; Abkhaz-specific morphological lookup, transducer initialization,
;;;; UD feature/POS mapping, and special handling for:
;;;;   - Coordination compounds (e.g. "ишнеи-шнеиуа"): two joined words
;;;;     that share morphological features, analyzed by matching readings
;;;;     of each part
;;;;   - Old-to-new orthography normalization via a separate FST
;;;;   - Relaxed analysis (with arbitrary schwa insertion) as fallback
;;;;   - Dictionary-based lemma validation (<NoLex>, <Lemma> markers)
;;;;   - Enclitic copula splitting for CoNLL-U export
;;;;   - Feature sorting according to a canonical order
;;;; ====================================================================

(in-package :parse)

;; ====================================================================
;; FST transducer parameters
;; ====================================================================

(defparameter *abk-analyzer* nil)
(defparameter *abk-relax-analyzer* nil)
(defparameter *abk-tokenizer* nil)
(defparameter *abk-old-to-new-orth* nil)

(defclass abnc-text (parsed-text)
  ())

;; without this, standalone parsing would skip the :after method below
(defmethod text-class ((variety (eql :abk)))
  'abnc-text)


#+test
(time (init-transducers :abk))

#+test
(cl-fst:fst-lookup
 *abk-relax-analyzer*
 "ушыриааиуа"
 (lambda (w l+f net)
   (declare (ignore w net))
   (print (list :relax l+f)))
 :mode :union)

#+test
(setf *abk-tokenizer*
      (make-instance 'cl-fst:fst-tokenizer
		     :token-boundary #.(string #\newline)
		     :file "projects:abnc;abk-tokenize.fst"))

(defvar *transducers-initialzed* nil)

;; Only CL-FST is used here, so Abkhaz needs the Xerox FST library even
;; when the rest of the system is built on foma.
(defmethod init-transducers ((language (eql :abk))
                             &key (transducer-dir "projects:abnc;")
                               &allow-other-keys)
  (let ((abk-orth-file "projects:abnc;abkhaz-old-to-new-orth.fst")
        (abk-file "projects:abnc;abkhaz.fst")
        (abk-relax-file "projects:abnc;abkhaz-relax.fst")
        ;;(abk-net nil)
        )
    (format t "~&Loading transducers for ~a…~%" language)
    (labels ((load-morph (file-list)
	       (u:collecting
		 (loop for name in file-list
		    do ;; (print name)
		      (format t "~&loading: ~s~%" name) 
		      (case name
			(:abkhaz-morph ;; not used!
			 (u:collect (make-instance 'cl-fst:fst-net :file abk-file :name :abk)))
			(:abkhaz-relax-morph ;; arbitrarily inserted schwas, not used!
			 (u:collect (make-instance 'cl-fst:fst-net :file abk-relax-file :name :abk-relax)))
			#+test
			(:abkhaz-morph
			 (u:collect (make-instance 'cl-foma:foma-net :file abk-file :name :abk)))
			#+test
			(:abkhaz-relax-morph ;; arbitrarily inserted schwas
			 (u:collect (make-instance 'cl-foma:foma-net :file abk-relax-file :name :abk-relax)))
			(:abkhaz-old-to-new-orth
			 (u:collect (make-instance 'cl-fst:fst-net :file abk-orth-file :name :abk)))

			(otherwise
			 (let ((file (u:concat transducer-dir name ".fst")))
			   (format t "~&loading: ~s~%" file) 
			   (if (probe-file file)
			       (u:collect
				   (make-instance
				    'cl-fst:fst-net
				    :file file
				    :name (intern (string-upcase name) :keyword)))
			       (warn "File not found: ~a" file)))))))))
      (setf *abk-tokenizer*
            (make-instance 'cl-fst:fst-tokenizer :token-boundary #.(string #\newline)
                           :file "projects:abnc;abk-tokenize.fst"))
      (setf *abk-analyzer*
            (load-morph '("abkhaz-verb" "abkhaz-noun")))
      (setf *abk-relax-analyzer*
            (load-morph '("abkhaz-verb-relax" "abkhaz-noun-relax" "abkhaz-redup")))
      (setf *abk-old-to-new-orth*
            (load-morph '(:abkhaz-old-to-new-orth))))
    )
  (setf *transducers-initialzed* t)
  (print :done))

(defparameter *use-simple-dict-p* nil)

(defparameter *abkhaz-sorted-features* (make-hash-table :test #'equal))

(when t
  (clrhash *abkhaz-sorted-features*)
  (let ((fid 0))
    (u:with-file-lines (line "projects:parse-cg3;sorted-features-abk.txt")
      (u:trim line)
      (unless (or (string= line "")
		  (char= (char line 0) #\#))
	(setf (gethash line *abkhaz-sorted-features*) fid)
	(incf fid)))))

;; A canonical order (from sorted-features.txt) makes identical analyses
;; compare equal.  Unlisted features sort last.
(defun sort-abkhaz-features (features)
  (sort features
	(lambda (f1 f2)
	  (< (gethash f1 *abkhaz-sorted-features* 1000)
	     (gethash f2 *abkhaz-sorted-features* 1000)))))

#+test
(print (lookup-abk-coord-compound "ишнеи-шнеиуа"))
#+test
(print (lookup-abk-coord-compound "ишааи-шааиуа"))
#+test
(print (lookup-abk-coord-compound "лхы-лҿы"))
#+test
(print (lookup-abk-coord-compound "О-о"))

;; ====================================================================
;; Coordination compound analysis
;; ====================================================================
;;
;; Abkhaz has two types of hyphenated coordination compounds:
;;   1. Two complete words with comparable features
;;      (e.g. …гьы-…гьы, ихы-игәы, иҟаз-ианиз)
;;   2. Verb-verb where the first part is prefixes + root only (VCoord)
;;
;; Each half is looked up independently, then readings are paired
;; where the feature sets are compatible (same POS, matching person/number,
;; etc.).  The result is a single reading with lemma "X=Y" and combined
;; features plus "CC" tag.
(defun lookup-abk-coord-compound (word &key (orthography :abk-cyr) print)
  (let ((hyphen-pos (position #\- word)))
    (when hyphen-pos
      (let* ((w1 (subseq word 0 (1+ hyphen-pos)))
	     (w2 (subseq word (1+ hyphen-pos)))
	     (hyphen nil)
	     (morph1 (lookup-morphology :abk w1 :orthography orthography :coord t))
	     (morph1 (or morph1
			 (and (setf hyphen t)
			      (lookup-morphology :abk (subseq word 0 hyphen-pos)
						 :orthography orthography :coord t))))
	     (morph2 (lookup-morphology :abk w2 :orthography orthography :coord t)))
        ;;(pprint (list morph1 morph2))
        (remove-duplicates
	 (u:collecting
	   (loop for (lemma1 features1) in morph1
	         do (loop for (lemma2 features2) in morph2
	                  ;; do (print (list lemma1 lemma2))
		          when
		          (labels ((find-feature (f &rest features)
                                     ;; find f in features (if given) or in features2
				     (find f (cond ((null features)
					            features2)
					           ((listp (car features))
					            (car features))
					           (t
					            features))
				           :test #'string=)))
		            (cond ((find "VCoord" features1 :test #'string=)
			           (and
                                    (find "V" features2 :test #'string=)
                                    ;; equal stems
                                    (equal lemma1 (subseq lemma2 0 (1+ (position #\- lemma2 :from-end t)))) ;; ??
                                    (loop for f in features1
				          always (or (equal f "VCoord")
                                                     (find-feature f)
						     (and (equal f "FPv:аа")
						          (find-feature "FPv:на"))))
				    ;; check for equal prefixes
				    
				    ))
			          (t
			           (and (loop for f in features1
				              always (or (find-feature f "CC" "<Relax>" "<Deriv>" "[Det]" "Det" "DO:Ad" "S:Ad")
						         (find-feature f)))
				        (loop for f in features2
				              always (or (not (find-feature f "Poss:Rel" "Why"))
						         (find-feature f features1)))))))
		          do (let* ((poss-or-det (find-if (lambda (f)
                                                            (or (equal f "Det")
                                                                (search "Poss:" f)))
                                                          features1))
                                    (keep-det2 (and poss-or-det (find poss-or-det features2 :test #'string=)))
                                    (reading (list (u:concat (if hyphen
							         lemma1
							         (subseq lemma1 0 (1- (length lemma1))))
						             "="
						             (if (and (not keep-det2) ;; always T?
                                                                      (> (length lemma2) 3)
                                                                      (find #\- lemma2 :end 3)
                                                                      #+ignore
							              (find "<PreAdj>" features2 :test #'string=)
                                                                      )
							         (subseq lemma2 (1+ (position #\- lemma2)))
							         lemma2))
					           ;; features1
					           (if print
					               (format nil "~{+~a~}" (append features2 '("CC")))
					               (append features2
                                                               (cond ((find "DO:Ad" features1 :test #'string=)
                                                                      '("DO:Ad"))
                                                                     ((find "S:Ad" features1 :test #'string=)
                                                                      '("S:Ad"))
                                                                     (t
                                                                      ()))
                                                               '("CC")
                                                               
                                                               ))
					           nil nil)))
		               (if print
			           (u:collect (print reading))
			           (u:collect reading))))))
         :test #'equal)))))

(defparameter *simple-dictionary* nil)

(defparameter *dictionary-lemma-table* (make-hash-table :test #'equal))

#+test
(print (lemma-in-dictionary "аа-ра́"))

;; Looks LEMMA up in *dictionary-lemma-table*, after normalizing the FST
;; lemma's segmentation and verbal-noun endings to dictionary form.  The
;; table is filled from outside this repository; while it is empty, every
;; lemma not matching the wordform is tagged <NoLex>.
(defun lemma-in-dictionary (lemma)
  (let ((hyph-pos (position #\- lemma :from-end t)))
    (when (and hyph-pos
               (or (>= hyph-pos 3)
                   (string= lemma "аа-ра́")) 
               (or (string= lemma "ра" :start1 (- (length lemma) 2))
                   (string= lemma "ра́" :start1 (- (length lemma) 3))))
      (setf lemma (u:concat (subseq lemma 0 hyph-pos) (subseq lemma (1+ hyph-pos)))))
    (let ((lemma (u:subst-substrings
                  lemma '("-заара" "заара" "-заара́" "заара́"
                          ;; "-ра" "ра" "-ра́" "ра́"
                          "·" "" ":" ""))))
      ;; (debug lemma)
      (or (gethash lemma *dictionary-lemma-table*)
          (and (= (count-if (lambda (c) (find c "аыеоу")) lemma) 1)
               ;; one-syllable words may have no accent in the dictionary
               (gethash (delete #\́ lemma) *dictionary-lemma-table*))))))

;; refine for lemmas with hyphen
(defun word-equals-lemma (word lemma)
  (equal word (delete-if (lambda (c) (find c '(#\- #\́ #\· #\:))) lemma)))

(defun word-equals-lemma-lc (word lemma)
  (equal (string-downcase word) (delete-if (lambda (c) (find c '(#\- #\́ #\· #\:))) lemma)))

#+test
(print (lemma-in-dictionary "а-к-ра́"))

(defun get-simple-translation (lemma features)
  (declare (ignore lemma features))
  nil)

#+test
(pprint (lookup-morphology :abk "сҽанырҵеит"))

;; ====================================================================
;; lookup-morphology :abk — main Abkhaz morphological lookup
;; ====================================================================
;;
;; Chains through: old-orth normalization → base FST → relaxed FST
;; (with schwa insertion) → coordination compound fallback.
;; The relaxed analyzer catches words where schwas have been dropped
;; in informal writing; its readings are tagged with <Relax>.
;; Results are sorted by lemma, then by feature-set length, and
;; redundant +Det readings are marked with [Det] when a non-Det
;; reading with the same features exists.

(defmethod lookup-morphology ((language (eql :abk)) word
                              &key mwe variety
                                coord ;; lookup abk coordinated compound segments?
                                (orthography :abk-cyr)
                                &allow-other-keys)
  ;;(print (list word language variety))
  (cond ((string= (string-downcase word) "иа")
         (values (list (list "иа́" "Pron Pers 3SgM" NIL NIL)
                       (list "иа́" "Cj Coord" NIL NIL)
                       (list "иа́" "Interj" NIL NIL)
                       )
                 word))
        (t
         (let ((lemmas+features ())
	       (stripped-word
	        (remove-if (lambda (c) 
		             (find c "ՙ‹›{}\\|"))
		           word))
	       (analyzer *abk-analyzer*))
           (cond ((and variety (not (eq variety :abk)))
                  (setf lemmas+features (list (list "-" (format nil "Foreign ~a" variety) nil nil))))
                 (analyzer
                  (when (eq orthography :abk-cyr-old)
                    (cl-fst:fst-lookup
                     *abk-old-to-new-orth*
                     stripped-word
                     (lambda (w norm net)
                       (declare (ignore w net))
                       (u:trim norm)
                       (setf stripped-word norm))))
                  (let ((reading-tree (dat:make-string-tree)))
                    (cl-fst:fst-lookup
                     *abk-relax-analyzer*
                     stripped-word
                     (lambda (w l+f net)
                       (declare (ignore w net))
                       (dolist (reading (u:split l+f #\newline nil nil t))
                         ;;(debug reading)
                         (when (find #\+ reading) ;; temp. workaround
                           (setf (dat:string-tree-get reading-tree reading) :relax))))
                     :mode :union)
                    (cl-fst:fst-lookup
                     analyzer
                     stripped-word
                     (lambda (w l+f net)
                       (declare (ignore w net))
                       ;;(print (list :base l+f))
                       (dolist (reading (u:split l+f #\newline nil nil t))
                         ;; possibly overwrites :relax
                         (when (find #\+ reading) ;; temp. workaround
                           (setf (dat:string-tree-get reading-tree reading) :base))))
                     :mode :union)
                    (dat:do-string-tree (reading mode reading-tree)
                      (let (#+test(acc-word stripped-word))
                        #+test
                        (cl-foma:foma-lookup *abk-analyzer*
                                             reading
                                             (lambda (w acc-words net)
                                               (declare (ignore w net))
                                               ;;(debug acc-words)
                                               (loop for acc-w in (u:split acc-words #\newline)
                                                     until (and (find #\́ acc-w)
                                                                (string= stripped-word (delete #\́ acc-w))
                                                                (setf acc-word acc-w))))
                                             :side :upper)
                        ;; move trailing features behind the lemma
                        ;; TODO: adapt for forms like агәҽанҵара́ (+Poss:1Sg*а-гә+Refl:1Sg+S:3SgM+LO:3SgNH*ҽ·а·н·ҵа-ра́+V+Aor+Dyn+Tr+Fin)
                        (let* ((lemma-start (or (position #\* reading) -1))
                               (f-start (position #\+ reading :start (max lemma-start 1)))
                               (features (if (= -1 lemma-start)
                                             (u:split (subseq reading f-start) #\+ nil nil t)
                                             (append (u:split (subseq reading f-start)
                                                              #\+ nil nil t)
                                                     (u:split (subseq reading 0 lemma-start)
                                                              #\+ nil nil t))))
                               (lemma (subseq reading (1+ lemma-start) f-start))
                               (features (if (eq mode :relax)
                                             (append features (list "<Relax>"))
                                             features))
                               (features (cond (coord
                                                features)
                                               ((find "Punct" features :test #'string=)
                                                features)
                                               (t
                                                (let ((lemma-in-dict (lemma-in-dictionary lemma)))
                                                  (cond ((word-equals-lemma word lemma)
                                                         (append features (list "<Lemma>")))
                                                        ((word-equals-lemma-lc word lemma)
                                                         (append features (list "<LemmaLC>")))
                                                        ((not lemma-in-dict)
                                                         (append features (list "<NoLex>")))
                                                        ((eq lemma-in-dict :hunting-lang)
                                                         (append features (list "<HuntingLang>")))
                                                        (t
                                                         features))))))
                               (features (sort-abkhaz-features features))
                               (rid -1))
                          
                          ;; add translations if needed
                          (if (and #+gekko *use-simple-dict-p* *simple-dictionary* (not coord))
                              (let ((trans-list (get-simple-translation lemma features)))
                                (dolist (trans (or trans-list (list (list "" ""))))
                                  (pushnew (list lemma
                                                 features
                                                 #+test(u:concat "[" acc-word "] "
                                                                 (substitute #\space #\+ features))
                                                 nil nil (list (incf rid)) trans)
                                           lemmas+features :test #'equal)))
                              (pushnew (list lemma
                                             features
                                             #+test(u:concat "[" acc-word "] "
                                                             (substitute #\space #\+ features))
                                             nil
                                             nil #+ignore(list (incf rid))) ;; ??
                                       lemmas+features :test #'equal))
                          
                          )))
                    ;;(debug lemmas+features)
                    (setf lemmas+features
                          (sort lemmas+features
                                (lambda (lf1 lf2)
                                  (or (string< (car lf1) (car lf2))
                                      (and (string= (car lf1) (car lf2))
                                           (< (length (cadr lf1)) (length (cadr lf2))))
                                      (and (string= (car lf1) (car lf2))
                                           (= (length (cadr lf1)) (length (cadr lf2)))
                                           (loop for f1 in (cadr lf1)
                                                 for f2 in (cadr lf2)
                                                 thereis (string< f1 f2)))))))
                    
                    ;; mark +Det reading if one without +Det exists
                    (setf lemmas+features
                          (loop with prev-lemma = "" ;; and collected = nil
                                and prev-features = ()
                                and prev-filtered-features = ()
                                for l+f in lemmas+features
                                for lemma = (car l+f)
                                and features = (cadr l+f)
                                and filtered-features = (remove-if (lambda (f)
                                                                     (find f '("<Relax>") :test #'string=))
                                                                   (cadr l+f))
                                ;; do (print (list :pl prev-lemma :l lemma :pf prev-features :f features))
                                if (and (string= prev-lemma lemma)
                                        (= (length prev-filtered-features)
                                           (1- (length filtered-features)))
                                        (let ((diff (set-difference filtered-features prev-filtered-features
                                                                    :test #'string=)))
                                          (and (car diff)
                                               (null (cadr diff))
                                               (string= (car diff) "Det"))))
                                do (setf (cdr prev-features) (append (cdr prev-features) (list "[Det]")))
                                else if (and (string= prev-lemma lemma)
                                             (= (length prev-filtered-features) (1- (length filtered-features)))
                                             (let ((diff (set-difference filtered-features prev-filtered-features
                                                                         :test #'string=)))
                                               (and (car diff)
                                                    (null (cadr diff))
                                                    (string= (car diff) "LO:3SgNH"))))
                                do (setf (cdr prev-features)
                                         (append (cdr prev-features) (list "[LO:3SgNH]")))
                                else
                                collect l+f
                                when (or (string/= lemma prev-lemma)
                                         (> (length filtered-features) (1+ (length prev-filtered-features))))
                                do (setf prev-features features
                                         prev-filtered-features filtered-features
                                         prev-lemma lemma))) 
                    
                    (unless coord
                      (when (null lemmas+features)
                        (setf lemmas+features
                              (lookup-abk-coord-compound word :orthography orthography)))
                      (loop for lf in lemmas+features
                            do (setf (cadr lf) (format nil "~{~a~^ ~}" (cadr lf)))))
	            ))
	         (mwe ;; don’t recognize foreign stuff as mwe
	          nil)
	         (t
	          (setf lemmas+features (list (list "-" (format nil "Foreign ~a" :abk) nil nil)))))
           (values lemmas+features stripped-word)))))

(defvar *tagset*)

(defparameter *abnc-to-ud-features* (make-hash-table :test #'equal))

(progn
  (clrhash *abnc-to-ud-features*)
  (u:with-file-fields ((&optional abnc-feature ud-features pos &rest rest)
                       "projects:parse-cg3;feature-names-abk.tsv" :empty-to-nil t :comment #\#)
    (declare (ignore rest))
    (when (or ud-features pos)
      (setf (gethash abnc-feature *abnc-to-ud-features*)
            (list ud-features (if (equal pos "x") t pos))))))

(defmethod strip-segmentation ((language (eql :abk)) lemma word)
  (cond ((< (length lemma) 5)
         lemma)
        ((and (> (length word) 4)
              (find #\- word :start 4)
              (find #\- lemma :start 4))
         (let ((hy-pos (position #\- lemma :from-end t :end (- (length lemma) 4))))
           (cond (hy-pos
                  (setf lemma (remove-if (lambda (c) (find c "-:·")) lemma :start (1+ hy-pos)))
                  ;; the hyphen may be that of the article, before position 3
                  (if (> hy-pos 3)
                      (remove-if (lambda (c) (find c "-:·")) lemma :start 3 :end hy-pos)
                      lemma))
                 (t
                  word))))
        (t
         (remove-if (lambda (c) (find c "-:·")) lemma :start 3))))

#+test
(print (strip-segmentation :abk "а-не́и=не́и-ра" "Ишнеи-шнеиуа"))
#+test
(print (strip-segmentation :abk "а-маа́ҭ=маа́ҭ" "мааҭк-мааҭк"))
#+test
(print (strip-segmentation :abk "а-ҟрым-ҿры́м-ра" "аҟрым-ҿры́мра"))
#+test
(print (strip-segmentation :abk "Леонид-иҧа" "Леонид-иҧа"))

;; ====================================================================
;; UD feature and POS mapping for Abkhaz
;; ====================================================================
;;
;; Maps ABNC tagset features to UD feature=value pairs.  The mapping
;; table is loaded from feature-names-abk.tsv.  Special cases:
;;   - StatPass overrides Dyn=Yes and Voice=Cau → Dyn=No + Voice=Pass
;;   - Cop + Cnd → Mood=Nec (necessitative), except for а́кә-заа-ра
;;   - Missing Mood defaults to Ind for finite verb forms

(defmethod morph-to-ud ((language (eql :abk)) morph &key drop-pos lemma)
  (let ((features (u:split morph #\space))
        (ud-features ())
        (pos nil))
    (setf features (delete-if (lambda (f) (find #\> f)) features))
    (setf pos (car features))
    (when drop-pos (pop features))
    (when (equal pos "VN")
      (push "VerbForm=Vnoun" ud-features))
    (dolist (f features)
      (when (equal f "Pred")
        (push "Dyn=No" ud-features))
      (cond ((and (equal f "Sg") (equal pos "PP")) ;; not sure why нахы́с has PP Sg
             nil)
            ((and (equal f "Neg") (equal pos "Pron"))
             nil)
            ((and (equal f "Pl") (equal pos "Adv"))
             nil)
            ;; "V Dyn Tr StatPass Fin Pres S:3 S:Ad"
            ((equal f "StatPass")
             (setf ud-features (delete "Dyn=Yes" ud-features :test #'string=))
             (setf ud-features (delete "Voice=Cau" ud-features :test #'string=))
             (push "Dyn=No" ud-features)
             (push "Voice=Pass" ud-features))
            ((and (equal f "Cop")
                  (not (equal lemma "а́кә-заа-ра"))
                  (find "Mood=Cnd" ud-features :test #'string=))
             (setf ud-features (delete "Mood=Cnd" ud-features :test #'string=))
             (setf ud-features (delete "VerbForm=NonFin" ud-features :test #'string=))
             (push "Mood=Nec" ud-features)
             (push "VerbForm=Fin" ud-features))
            ((and (equal f "Q") (not (equal pos "V")))
             nil)
            (t
             (destructuring-bind (&optional ud is-pos) (gethash f *abnc-to-ud-features*)
               (when (and ud (not is-pos))
                 (dolist (f (u:split ud #\|))
                   (when (equal f "Number=Card")
                     (setf ud-features (delete "Number=Sing" ud-features :test #'string=)))
                   (pushnew f ud-features :test #'string=
                            :key (lambda (fv) (subseq fv 0 (position #\= fv))))))))))
    ;; all finite verb forms need Mood
    (when (and (find-if (lambda (f) (equal (string< "Tense=" f) 6)) ud-features)
               (find "VerbForm=Fin" ud-features :test #'string=)
               (not (find-if (lambda (f) (equal (string< "Mood=" f) 5)) ud-features)))
      (push "Mood=Ind" ud-features))
    (when (equal pos "Pron")
      (cond ((find-if (lambda (f) (eq (string< "PronType=" f) 9)) ud-features)
             nil)
            ((find lemma '("зегьы́" "дасу́") :test #'string=)
             (push "PronType=Tot" ud-features))
            ((find lemma '("акы́" "акгьы́" "руаӡәы́к" "руаӡәы́" "знтәы́к") :test #'string=)
             (push "PronType=Ind" ud-features))))
    (if ud-features
        (format nil "~{~a~^|~}" (sort ud-features #'string-lessp))
        "_")))

#+test ;; ҳзеибадыруамызт wrong analysis ;; V Dyn Tr Fin Impf Neg S:Rec DO:1Pl
(print (morph-to-ud :abk "V Dyn Intr Fin Impf Neg S:Rec PO:1Pl"))

#+test
(print (morph-to-ud :abk "Adv Pl Poss:3Pl"))


#+test
(print (morph-to-ud "V Stat NonFin Pres Conj-I S:3 IO:3SgNH Cop"))
#+test
(print (morph-to-ud-pos "V Stat NonFin Pres Conj-I S:3 IO:3SgNH Cop"))

#+test
(print (morph-to-ud-pos :abk "Pron Int Pred NonFin Past Q S:3SgH"))
#+test
(print (morph-to-ud :abk "Pron Int Pred NonFin Past Q S:3SgH"))
#+test
(print (morph-to-ud-pos "Noun Prop Name <Lemma> >NSUBJ"))
#+test
(print (morph-to-ud-pos "V Stat Fin Pres S:3 IO:1Sg Cop"))
#+test
(print (morph-to-ud-pos "V Dyn Fin Pres S:3 IO:1Sg Cop"))
#+test
(print (morph-to-ud-pos "Noun NH Sg NumPfx Cop"))
#+test
(print (morph-to-ud "V Stat Fin Pres S:3 IO:1Sg Cop"))

#+test
(print (morph-to-ud "V Stat NonFin Pres Conj-I S:3 IO:3SgNH Cop" :lemma "а́кә-заа-ра"))

#+test
(print (morph-to-ud "V Dyn Tr StatPass Fin Pres S:3 S:Ad"))

#+test
(print (morph-to-ud-pos :abk "Pron Int H Pres Q:3Pl"))
#+test
(print (morph-to-ud "Pron Int H Pres Q:3Pl"))

(defmethod morph-to-ud-pos ((language (eql :abk)) morph &optional relation)
  (let ((features (u:split morph #\space))
        (pos nil)
        (v nil)
        (dyn nil))
    (dolist (f features)
      (cond ((equal f "Dyn")
             (setf dyn t))
            ((equal f "V")
            (setf v t)))
      (destructuring-bind (&optional ud is-pos) (gethash f *abnc-to-ud-features*)
        ;;(print (list is-pos pos f features))
        (cond ((null is-pos)
               nil)
              ((equal is-pos "CCONJ")
               (unless pos
                 (setf pos is-pos)))
              ((equal is-pos "AUX")
               (setf pos is-pos))
              ((and (equal f "Pron") ;; дызу́сҭа
                    (find "Int" features :test #'equal))
               (setf pos "VERB"))
              ((equal relation "AUX")
               (setf pos "AUX"))
              ((equal relation "COP")
               (setf pos "AUX"))
              ((not (eq is-pos t))
               (setf pos is-pos))
              #+ignore
              ((and (equal pos "AUX") ;; а́кә-ха-ра
                    (equal f "Dyn"))
               (setf pos "VERB"))
              (ud
               (unless (and (equal ud "AUX") (or dyn (not v)))
                 (setf pos ud))))))
    pos))

;; ====================================================================
;; Enclitic copula splitting (CoNLL-U export)
;; ====================================================================
;;
;; UD treats the enclitic copula as a token of its own.  Returns just
;; WORD when nothing is split off, otherwise (values host clitic
;; clitic-lemma clitic-features); the "_" marks on host and clitic tell
;; the CoNLL writer where to join them again in the sentence text.
(defun abk-split-clitics (word is-cop)
  ;; (print (list word is-cop))
  (cond ((not is-cop)
         word)
        ((< (length word) 4)
         word)
        ((or (string= "оуп" word :start2 (- (length word) 3))
             (string= "ауп" word :start2 (- (length word) 3)))
         (values (u:concat (subseq word 0 (- (length word) 3)) "а_")
                 "_ауп"
                 "а́кә-заа-ра"
                 "V Stat Fin Pres S:3 IO:3SgNH Cop"
                 ))
        ((or (string= "оума" word :start2 (- (length word) 4))
             (string= "аума" word :start2 (- (length word) 4)))
         (values (u:concat (subseq word 0 (- (length word) 4)) "а_")
                 "_аума"
                 "а́кә-заа-ра"
                 "V Stat NonFin Pres Q S:3 IO:3SgNH Cop"))
        (t
         word)))


;; postprocessing:
;; swap head and dependent for copula constructions
(defmethod process-text :after ((text abnc-text) (mode (eql :disambiguate))
                                &key dependencies no-postprocessing &allow-other-keys)
  ;; *text*
  (when (and dependencies (not no-postprocessing))
    (let ((subtoken-count (reduce #'+ (token-array text)
                                  :key (lambda (token) (length (getf token :subtokens)))
                                  :initial-value 0)))
      ;; map self -> id
      (initialize-depid-array text :subtoken-count subtoken-count)
      (let (;;(depid-array (depid-array text)) ;; self -> id
            (text-array (text-array text)))
        (loop for token across text-array
              when (equal (getf token :label) "XCOMP")
              do (let* ((self (getf token :self))
                        (parent (getf token :parent))
                        (parent-dep (when (> parent -1)
                                      (aref (depid-array text) parent)))
                        (parent-id (getf parent-dep :token))
                        (parent-token (cond ((null parent-dep)
                                             nil)
                                            ((> (ash parent-id -32) 0)
                                             (nth (1- (ash parent-id -32))
                                                  (getf (aref text-array (logand parent-id (- (ash 1 32) 1)))
                                                        :subtokens)))
                                            (t
                                             (aref text-array parent-id)))))
                   ;;(debug parent-dep)
                   (when (and parent-dep
                              (find-if (lambda (lemma)
                                         ;;(debug lemma)
                                         (string= lemma "а́кә-заа-ра")
                                         ;; (find lemma '("а́кә·ха-ра" "а́кә-заа-ра") :test #'string=)
                                         )
                                       (getf parent-token :morphology)
                                       :key #'car))
                     (mapc (lambda (c) ;; children of the node
                             (let* ((child-id (getf (aref (depid-array text) c) :token))
                                    (child
                                     (cond ((> (ash child-id -32) 0)
                                            (nth (1- (ash child-id -32))
                                                 (getf (aref text-array (logand child-id (- (ash 1 32) 1)))
                                                       :subtokens)))
                                           (t
                                            (aref text-array child-id)))))
                               ;;(print (list :child c :self self))
                               (unless (= (getf child :parent) self)
                                 (setf (getf child :parent) self))))
                           (getf parent-dep :children))
                     ;; swap parent and child
                     (let ((tp (getf token :parent)))
                       ;; (print (list :self self :token (getf token :self) :parent tp))
                       (setf
                        ;; let parent of old parent become parent of new parent
                        (getf token :parent) (getf parent-token :parent)
                        ;; same with labels
                        (getf token :label) (getf parent-token :label)
                        ;; let token become parent of old parent
                        (getf parent-token :parent) tp
                        ;; set label to COP resp. AUX
                        (getf parent-token :label)
                        "COP"))
                     ;; necessary only if there is more than one swap to be done
                     (initialize-depid-array text :subtoken-count subtoken-count)))
              )
        ;; fix comma attachment
        (loop with right-parents = ()
              for token across text-array
              for i from 0
              for comma = (and (equal (getf token :label) "PUNCT")
                               (find (getf token :word) '("," "–" ";xxx") :test #'string=))
              for self = (getf token :self)
              when self
              do (setf right-parents (delete-if (lambda (p) (< p self)) right-parents))
              when (eql (getf token :parent) -1)
              do (setf (getf token :label) "ROOT")
              when comma
              do ;; (print (list :self self :right right-parents))
              (loop with done = nil
                    for j from (1+ i) below (length text-array)
                    for right-token = (aref text-array j)
                    for right-self = (getf right-token :self)
                    ;; while (listp right-token)
                    do (cond ((find right-self right-parents)
                              ;;(print (list (getf token :parent) :-> max-parent))
                              (setf (getf token :parent) right-self
                                    done t))
                             ((and (integerp (getf right-token :parent))
                                   (< (getf right-token :parent) self))
                              ;;(print (list (getf token :parent) :->> (getf right-token :self)))
                              (setf (getf token :parent) (getf right-token :self)
                                    done t)))
                    until done)
              when (getf token :parent)
              do (push (getf token :parent) right-parents))))))


(process-run-function "init-abk-transducers"
                      (lambda ()
                        (init-transducers :abk)))

#+test
(write-text-json (parse-text "Аӡҕаб бзиоуп." :variety :abk)
                 *standard-output*)

:eof
