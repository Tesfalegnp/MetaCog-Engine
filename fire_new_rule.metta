;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; MeTTa Metacognitive Engine: Backward/Forward Chainers + Rule Synthesizer ;; 
;; - No lambdas used (MeTTa style).
;; - Works with curried rules of the form (-> P1 (-> P2 ... Conclusion)).
;; - Synthesizes NEW rules by composing fired/chainable rules, explains steps,
;;   and stores new rules back into the AtomSpace.
;; - Includes test cases and expected results.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; =====================================================
;; 0- Set up spaces
;; =====================================================
!(bind! &kb (new-space))
!(bind! &meta (new-space))        ;; meta space for counters, logs

(= (space) &kb)
(= (metaspace) &meta)

;; a simple numeric counter to name synthesized rules as (SR N)
!(add-atom &meta (: counter Z))          ;; start at 0

(: next-id (-> $a Nat))
(= (next-id $m)
   (let* (((: counter $n) (match $m (: counter $n) $n))
          ($n1 (S $n))
          ($_ (bind! $m (: counter $n1))))
     $n1))

;; add synthesized rule with fresh name (SR N)
(: add-sr (-> $a $b $b))
(= (add-sr $kb $rule)
   (let* (($id (next-id (metaspace)))
          ($name (SR $id))
          ($_ (add-atoms-nodup $kb (: $name $rule))))
     (: $name $rule)))

;; log explanations into meta space
(: log-explain (-> $a $b $b))
(= (log-explain $m $note)
   (let* (($_ (add-atoms-nodup $m (: EXPLAIN $note)))) $note))

;; =====================================================
;; 1- Backward DTL Curried and Iterative Wrapper
;; =====================================================
(: syn (-> $a Nat $b $b))
(= (syn $kb $_ (: $prf $ccln)) (match $kb (: $prf $ccln) (: $prf $ccln)))
(= (syn $kb (S $k) (: ($prfabs $prfarg) $ccln))
   (let* (((: $prfabs (-> $prms $ccln)) (syn $kb $k (: $prfabs (-> $prms $ccln))))
          ((: $prfarg $prms) (syn $kb $k (: $prfarg $prms))))
     (: ($prfabs $prfarg) $ccln)))

(: isyn (-> $a Nat Nat $b $b))
(= (isyn $kb $depth Z $query) $query)
(= (isyn $kb $depth (S $k) $query)
   (let* (($cres (collapse (syn $kb $depth $query)))
          ($dummy (add-atoms-nodup $kb $cres)))
     (isyn $kb $depth $k (superpose $cres))))

;; alias bc (backward chainer) used by forward chainer
(: bc (-> $a Nat $b $b))
(= (bc $kb $_ (: $prf $ccln)) (match $kb (: $prf $ccln) (: $prf $ccln)))
(= (bc $kb (S $k) (: ($prfabs $prfarg) $ccln))
   (let* (((: $prfabs (-> $prms $ccln)) (bc $kb $k (: $prfabs (-> $prms $ccln))))
          ((: $prfarg $prms) (bc $kb $k (: $prfarg $prms))))
     (: ($prfabs $prfarg) $ccln)))

;; =====================================================
;; 2- Forward DTL Curried and Iterative Wrapper
;; =====================================================
(: fcc (-> $a Nat $b $b))
(= (fcc $kb $_ (: $prf $prms)) (: $prf $prms))
(= (fcc $kb (S $k) (: $prfarg $prms))
   (let (: $prfabs (-> $prms $ccln)) (bc $kb $k (: $prfabs (-> $prms $ccln)))
     (fcc $kb $k (: ($prfabs $prfarg) $ccln))))
(= (fcc $kb (S $k) (: $prfabs (-> $prms $ccln)))
   (let (: $prfarg $prms) (bc $kb $k (: $prfarg $prms))
     (fcc $kb $k (: ($prfabs $prfarg) $ccln))))

(: ifcc (-> $a Nat Nat $b $b))
(= (ifcc $kb $depth Z $prms) $prms)
(= (ifcc $kb $depth (S $k) $prms)
   (let* (($res (fcc $kb $depth $prms))
          ($cres (collapse $res))
          ($dummy (add-atoms-nodup $kb $cres)))
     (ifcc $kb $depth $k (superpose $cres))))

;; =====================================================
;; 3- Knowledge Base (Facts + Rules provided by user)
;; =====================================================
;; Facts
!(add-atom &kb (: FACT1 (something is moving)))
!(add-atom &kb (: FACT2 (man can move)))
!(add-atom &kb (: FACT3 (i driving car)))

!(add-atom &kb (: FACT4 (Ethiopia is country)))
!(add-atom &kb (: FACT5 (Ethiopia peoples_are black)))
!(add-atom &kb (: FACT6 (Africa countrys_are poor)))

!(add-atom &kb (: FACT7 (sun is shining)))
!(add-atom &kb (: FACT8 (farmer remove weeding)))
!(add-atom &kb (: FACT9 (soil is dry)))
!(add-atom &kb (: FACT10 (you have water)))

!(add-atom &kb (: FACT11 (birds are singing)))
!(add-atom &kb (: FACT12 (birds_sound is morning_alarm)))

!(add-atom &kb (: FACT13 (Today is Thursday)))
!(add-atom &kb (: FACT14 (Thursday has Task_presentation)))

;; Rules (curried)
!(add-atom (space) (: R1 
                     (-> (Ethiopia is country)
                        (-> (Ethiopia peoples_are black)
                              (Ethiopia one_of Africas_country)))))
!(add-atom (space) (: R2 
                     (-> (Africa countrys_are poor)
                        (-> (Ethiopia one_of Africas_country)
                              (Ethiopia is poor)))))

!(add-atom (space) (: R3 (-> (sun is shining)
                           (-> (farmer remove weeding)
                            (plants grow well)))))

!(add-atom (space) (: R4 (-> (soil is dry) 
                                 (-> (plants grow well)
                                       (plants need water)))))

!(add-atom (space) (: R5 (-> (you have water) 
                        (-> (plants need water) 
                             (you should water plants)))))

!(add-atom (space) (: R6
                (-> (i see man)
                    (-> (i driving car)
                        (car should stop)))))

!(add-atom (space) (: R7
                (-> (something is moving)
                     (-> (man can move)
                             (i see man)))))
                         
!(add-atom (space) (: R8 
                        (-> (birds are singing)
                        (-> (birds_sound is morning_alarm)
                            (i should wake_up)))))

!(add-atom (space) (: R9 (-> (Today is Thursday)     
                              (-> (Thursday has Task_presentation) 
                                   (i Come to Mexico Office)))))

!(add-atom (space) (: R10 (-> (Now four oclock)
                                (-> (i come to Mexico Office)
                                    (I should Start Presentation)))))

;; =====================================================
;; 4- Metacognitive Rule Composer (Synthesis)
;; =====================================================
;; Compose 2 rules when the conclusion of the first matches a premise of the second.
;; We cover both orders for the 2nd premise.

(: compose2 (-> $b $b $b))

;; Simple (-> A B), (-> B C) => (-> A C)
(= (compose2 (-> $a $b) (-> $b $c)) (-> $a $c))

;; Curried: (-> P1 (-> P2 C)), (-> C (-> P3 D)) => (-> P1 (-> P2 (-> P3 D)))
(= (compose2 (-> $p1 (-> $p2 $c)) (-> $c (-> $p3 $d)))
   (-> $p1 (-> $p2 (-> $p3 $d))))

;; Curried: (-> P1 (-> P2 C)), (-> P3 (-> C D)) => (-> P1 (-> P2 (-> P3 D)))
(= (compose2 (-> $p1 (-> $p2 $c)) (-> $p3 (-> $c $d)))
   (-> $p1 (-> $p2 (-> $p3 $d))))

;; Also allow chaining already-curried on the left with deeper arity
(= (compose2 (-> $p1 (-> $p2 (-> $p3 $c))) (-> $c (-> $p4 $d)))
   (-> $p1 (-> $p2 (-> $p3 (-> $p4 $d)))))

(= (compose2 (-> $p1 (-> $p2 (-> $p3 $c))) (-> $p4 (-> $c $d)))
   (-> $p1 (-> $p2 (-> $p3 (-> $p4 $d)))))

;; helper: get a rule body by name from $kb
(: rule-of (-> $a $b $b))
(= (rule-of $kb $rname) (match $kb (: $rname $rbody) $rbody))

;; Try composing two named rules; if composition matches, add synthesized rule.
(: try-compose-named (-> $a $b $b $b))
(= (try-compose-named $kb $r1 $r2)
   (let* (($b1 (rule-of $kb $r1))
          ($b2 (rule-of $kb $r2))
          ($new (compose2 $b1 $b2))
          ($sr (add-sr $kb $new))
          ($note (compose-step $r1 $r2 $sr)))
     (log-explain (metaspace) $note)))

;; Explain a single synthesis step (structured, human-readable atoms)
(: compose-step (-> $b $b $b $b))
(= (compose-step $r1 $r2 (: $srname $new))
   (: synthesis-step 
      (used $r1 $r2) 
      (formed $srname $new)))

;; Enumerate all rule names in $kb
(: rule-names (-> $a $b))
(= (rule-names $kb) (match $kb (: $rname (-> $x $y)) $rname))

;; Cartesian try compose for all ordered pairs (r1, r2), with simple dedup
(: synth-all-once (-> $a $b))
(= (synth-all-once $kb)
   (let* (($r (rule-names $kb))
          ($pairs (cartesian $r $r))
          ($steps (superpose (map (\ $p (let* ((($a $b) $p)) (try-compose-named $kb $a $b))) $pairs))))
     $steps))

;; NOTE: `map` and `cartesian` are provided in some MeTTa envs; if not, replace with explicit matches.
;; For portability, we'll add a fallback enumerator over pairs using matching.

(: pairs (-> $a $b))
(= (pairs $kb) (match $kb (: $r1 (-> $x1 $y1)) (match $kb (: $r2 (-> $x2 $y2)) ($r1 $r2))))

(: synth-all-once-fallback (-> $a $b))
(= (synth-all-once-fallback $kb)
   (superpose (match $kb (: $r1 (-> $x1 $y1))
                (match $kb (: $r2 (-> $x2 $y2))
                  (try-compose-named $kb $r1 $r2)))))

;; Iterate synthesis up to N rounds
(: synth-iterate (-> $a Nat $b))
(= (synth-iterate $kb Z) (match (metaspace) (: EXPLAIN $x) (: EXPLAIN $x)))
(= (synth-iterate $kb (S $k))
   (let* (($round (synth-all-once-fallback $kb)))
     (synth-iterate $kb $k)))

;; =====================================================
;; 5- SELF-REFLECT: Only keep novel, meaningful synthesized rules
;;    (filters out trivial A->A and exact duplicates via add-atoms-nodup)
;; =====================================================
(: trivial? (-> $b $b))
(= (trivial? (-> $a $a)) true)
(= (trivial? $_) false)

(: add-sr-nontrivial (-> $a $b $b))
(= (add-sr-nontrivial $kb $rule)
   (let* (($t (trivial? $rule)))
     (if $t
         (: SKIPPED $rule)
         (add-sr $kb $rule))))

;; =====================================================
;; 6- Sample Meta Synthesis Targets (explicit calls)
;; =====================================================
;; For determinism in tests, we synthesize specific chains.

;; Chain 1: R1 + R2 => SR?: (Africa poor) -> (Ethiopia is country) -> (Ethiopia peoples_are black) -> (Ethiopia is poor)
(: SYNTH-R1-R2 (-> $a $b))
(= (SYNTH-R1-R2 $kb)
   (let* (($b1 (rule-of $kb R1))
          ($b2 (rule-of $kb R2))
          ($new (compose2 $b1 $b2)))
     (add-sr $kb $new)))

;; Chain 2: R3 + R4 => SR?: (sun shining)->(farmer remove weeding)->(soil dry)->(plants need water)
(: SYNTH-R3-R4 (-> $a $b))
(= (SYNTH-R3-R4 $kb)
   (let* (($b1 (rule-of $kb R3))
          ($b2 (rule-of $kb R4))
          ($new (compose2 $b1 $b2)))
     (add-sr $kb $new)))

;; Chain 3: (R3⨟R4) + R5 => SR?: add (you have water) => (you should water plants)
(: SYNTH-AGRI (-> $a $b))
(= (SYNTH-AGRI $kb)
   (let* (((: $srname $mid) (SYNTH-R3-R4 $kb))
          ($b2 (rule-of $kb R5))
          ($new (compose2 $mid $b2)))
     (add-sr $kb $new)))

;; Chain 4: R7 + R6 => SR?: moving & man-can-move & i-driving-car => car should stop
(: SYNTH-MOVE-STOP (-> $a $b))
(= (SYNTH-MOVE-STOP $kb)
   (let* (($b1 (rule-of $kb R7))
          ($b2 (rule-of $kb R6))
          ($new (compose2 $b1 $b2)))
     (add-sr $kb $new)))

;; Chain 5: R9 + R10 (EXPECTED to FAIL to synthesize due to mismatch: "Come" vs "come")
(: TRY-R9-R10 (-> $a $b))
(= (TRY-R9-R10 $kb)
   (let* (($b1 (rule-of $kb R9))
          ($b2 (rule-of $kb R10))
          ($new (compose2 $b1 $b2)))
     (add-sr-nontrivial $kb $new)))

;; =====================================================
;; 7- TEST CASES
;; =====================================================

;; --- Test 1: Backward chaining a known rule instance ---
;; Query: Can we see a man if something is moving and man can move?
;; Use bc with depth (S (S Z)) on the rule abstraction of R7.

;; Expected: (: (R7 (FACT1 FACT2)) (i see man)) will be added/returned.

;; Run:
;; (bc (space) (S (S Z)) (: R7 (-> (something is moving) (-> (man can move) (i see man)))))

;; --- Test 2: Forward chaining from a fact using R7 then R6 (indirectly) ---
;; Source: (: FACT1 (something is moving))  (assumed true)
;; We also have FACT2 and FACT3 in KB.
;; Run iteratively to let new facts accumulate.

;; Run:
;; (ifcc (space) (S (S (S Z))) (S (S Z)) (: FACT1 (something is moving)))
;; Expected among results and added atoms (after some iterations):
;;     (: R7 (i see man))
;;     (: R6 (car should stop))

;; --- Test 3: Synthesis R1⨟R2 ---
;; Run:
;; (SYNTH-R1-R2 (space))
;; Expected NEW rule stored (name will be (SR N)) with body:
;;   (-> (Africa countrys_are poor)
;;       (-> (Ethiopia is country)
;;           (-> (Ethiopia peoples_are black)
;;               (Ethiopia is poor))))

;; --- Test 4: Synthesis R3⨟R4 and then (R3⨟R4)⨟R5 ---
;; Run:
;; (SYNTH-R3-R4 (space))
;; (SYNTH-AGRI (space))
;; Expected NEW rules:
;;   SRa: (-> (sun is shining)
;;            (-> (farmer remove weeding)
;;                (-> (soil is dry)
;;                    (plants need water))))
;;   SRb: (-> (sun is shining)
;;            (-> (farmer remove weeding)
;;                (-> (soil is dry)
;;                    (-> (you have water)
;;                        (you should water plants)))))

;; --- Test 5: Synthesis R7⨟R6 (movement to stop car) ---
;; Run:
;; (SYNTH-MOVE-STOP (space))
;; Expected NEW rule:
;;   (-> (something is moving)
;;       (-> (man can move)
;;           (-> (i driving car)
;;               (car should stop))))

;; --- Test 6: Attempt R9⨟R10 (should not meaningfully synthesize)
;; Run:
;; (TRY-R9-R10 (space))
;; Expected: Either SKIPPED or a rule that does not match due to symbol mismatch.
;; Reason: R9 concludes (i Come to Mexico Office) but R10 expects (i come to Mexico Office).

;; =====================================================
;; 8- DEMO: Full meta-loop (one pass) + explanation dump
;; =====================================================

;; Run one synthesis pass over all pairs, then view explanations:
;; (synth-all-once-fallback (space))
;; (match (metaspace) (: EXPLAIN $x) (: EXPLAIN $x))

;; You can also inspect all synthesized rules now stored in &kb:
;; (match (space) (: (SR $n) $body) (: (SR $n) $body))

;; =====================================================
;; 9- OPTIONAL: Use synthesized rules in chaining
;; =====================================================
;; Example: After SRb exists (agri mega-rule), forward chain from facts FACT7, FACT8, FACT9, FACT10
;; Run:
;; (ifcc (space) (S (S (S (S Z)))) (S (S Z)) (: FACT7 (sun is shining)))
;; Expected among results: (: (SR $n) (you should water plants))




;; =====================================================
;; 10- Notes
;; =====================================================
;; - add-atoms-nodup prevents exact duplicates.
;; - Composition is purely syntactic/unification-based; it does not invent new
;;   variables—just composes matching intermediate conclusions.
;; - To expand to more arities, add more compose2 patterns mirroring the ones above.
;; - For the (R9,R10) mismatch, fix the symbol case to enable synthesis.

;;;;;;;;;;;;;;;;;;;;;;;;;;;; END ;;;;;;;;;;;;;;;;;;;;;;;;;;;;
