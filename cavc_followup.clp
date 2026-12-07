;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; AVSD REPAIR FOLLOW-UP
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; INCLUSION CRITERIA FACT TEMPLATES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftemplate prematurity
    (slot premie (type SYMBOL)
        (allowed-symbols yes no)))

(deftemplate gestational_age
    (slot gest_age (type INTEGER)
        (range 25 36)))

(deftemplate patient
    (slot t_21 (type SYMBOL) (allowed-symbols yes no))
    (slot lung_disease (type SYMBOL) (allowed-symbols yes no)))

(deftemplate cavc
    (slot balanced (type SYMBOL) (allowed-symbols yes no))
    (slot sx_age (type SYMBOL) (allowed-symbols yes no))
    (slot complete_repair (type SYMBOL) (allowed-symbols yes no))
    (slot other_repair (type SYMBOL) (allowed-symbols yes no)))

(deftemplate additional_repair
    (slot avv_repair (type SYMBOL) (allowed-symbols yes no)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; EXCLUSION CRITERIA FACT TEMPLATES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftemplate post_op
    (slot ecmo (type SYMBOL) (allowed-symbols yes no))
    (slot extubate (type SYMBOL) (allowed-symbols yes no)))

(deftemplate room_air
    (slot wean_ra (type SYMBOL) (allowed-symbols yes no)))

(deftemplate post_op_support
    (slot ph_drugs (type SYMBOL) (allowed-symbols yes no))
    (slot tubes (type SYMBOL) (allowed-symbols yes no)))

(deftemplate discharge_diuretics
    (slot diuretics (type SYMBOL) (allowed-symbols yes no)))

(deftemplate discharge
    (slot hf_drugs (type SYMBOL) (allowed-symbols yes no))
    (slot discharge_bnp (type SYMBOL) (allowed-symbols yes no)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; DISCHARGE ECHO AND RESIDUAL LESION SCORE FACT TEMPLATES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftemplate discharge_echo
    (slot quality_echo (type SYMBOL) (allowed-symbols poor fair good excellent)))

(deftemplate left_ventricle
    (slot lv_fxn (type SYMBOL) (allowed-symbols normal mild moderate severe))
    (slot lavv_reg (type SYMBOL) (allowed-symbols yes no)))

(deftemplate left_av_valve
    (slot lavv_reg_quant (type SYMBOL) (allowed-symbols trivial mild moderate severe)))

(deftemplate left_inflow
    (slot lavv_stenosis (type INTEGER FLOAT) (range 0 25)))

(deftemplate right_ventricle
    (slot rv_fxn (type SYMBOL) (allowed-symbols normal mild moderate severe))
    (slot ravv_reg (type SYMBOL) (allowed-symbols yes no)))

(deftemplate right_av_valve
    (slot ravv_reg_quant (type SYMBOL) (allowed-symbols trivial mild moderate severe)))

(deftemplate right_inflow
    (slot ravv_stenosis (type INTEGER FLOAT) (range 0 25)))

(deftemplate atrial_septum
    (slot asd (type SYMBOL) (allowed-symbols yes no)))

(deftemplate atrial_defect_size
    (slot asd_size (type INTEGER FLOAT) (range 1 10)))

(deftemplate ventricular_septum
    (slot vsd (type SYMBOL) (allowed-symbols yes no)))

(deftemplate ventricular_defect_size
    (slot vsd_size (type INTEGER FLOAT) (range 1 10)))

(deftemplate residual_lesion_score
    (slot rls (type INTEGER) (range 1 2)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; TEMPLATES TO TRACK WHETHER INCLUSION AND EXCLUSION CRITERIA ARE MET
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftemplate inclusion
    (slot criteria_met (type SYMBOL) (allowed-symbols yes no unknown)))

(deftemplate exclusion
    (slot criteria_met (type SYMBOL) (allowed-symbols yes no unknown)))

(deftemplate cavc_followup
    (slot meets_criteria (type SYMBOL) (allowed-symbols yes no unknown possible)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; INCLUSION CRITERIA RULES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule initialize
    =>
    (assert (cavc_followup (meets_criteria unknown)))
    (assert (inclusion (criteria_met unknown)))
    (assert (exclusion (criteria_met unknown)))
)

(defrule reading_input_initial
    =>
    (printout t "Was your patient born premature (yes or no)? ")
    (bind ?premie (read))
    (assert (prematurity (premie ?premie)))
)

(defrule reading_input_gest_age
    (prematurity (premie yes))
    =>
    (printout t "What was the gestational age at birth (25-36 weeks)? ")
    (bind ?gest_age (read))
    (assert (gestational_age (gest_age ?gest_age)))
)

(defrule reading_input_patient_and_cavc
    (or (prematurity (premie no))
        (gestational_age (gest_age ?weeks)))
    =>
    (printout t "Was the patient diagnosed with trisomy 21 (yes or no)? ")
    (bind ?t_21 (read))
    (printout t "Did the patient have significant lung disease prior to surgical repair (yes or no)? ")
    (bind ?lung_disease (read))
    (assert (patient (t_21 ?t_21) (lung_disease ?lung_disease)))

    (printout t "Was the CAVC deemed to be balanced prior to repair (yes or no)? ")
    (bind ?balanced (read))
    (printout t "Did the repair happen before 6 months of age (yes or no)? ")
    (bind ?sx_age (read))
    (printout t "Did the patient undergo complete AV canal repair (yes or no)? ")
    (bind ?complete_repair (read))
    (printout t "Did the patient have additional interventions at the time of the canal repair (yes or no)? ")
    (bind ?other_repair (read))
    (assert (cavc (balanced ?balanced) (sx_age ?sx_age)
                  (complete_repair ?complete_repair) (other_repair ?other_repair)))
)

(defrule reading_input_avv_repair
    (cavc (other_repair yes))
    =>
    (printout t "Was it an AV valve repair (yes or no)? ")
    (bind ?avv_repair (read))
    (assert (additional_repair (avv_repair ?avv_repair)))
)

(defrule patient-characteristics-met
    (logical
        (patient (lung_disease no))
        (or (patient (t_21 yes)) (patient (t_21 no)))
        (or (prematurity (premie no))
            (and (prematurity (premie yes)) (gestational_age (gest_age ?weeks))
                 (test (< 32 ?weeks)) (test (>= 36 ?weeks)))))
    =>
    (assert (pt_chara 1))
)

(defrule cavc-characteristics-met
    (logical
        (cavc (balanced yes) (sx_age yes) (complete_repair yes))
        (or (cavc (other_repair no))
            (and (cavc (other_repair yes)) (additional_repair (avv_repair yes)))))
    =>
    (assert (cavc_chara 1))
)

(defrule ph_risk_at_initial_screen
    (logical
        (or (and (prematurity (premie yes)) (gestational_age (gest_age ?weeks))
                 (test (>= ?weeks 25)) (test (>= 32 ?weeks)))
            (patient (lung_disease yes))
            (cavc (sx_age no))))
    =>
    (assert (at_risk_ph 1))
    (assert (initial_ph_exclusion yes))
)

(defrule trisomy_21_ph_risk
    (patient (t_21 yes))
    =>
    (assert (at_risk_ph 1))
    (printout t "Baseline PH risk factor: trisomy 21." crlf)
)

(defrule cavc_outside_scope
    (logical
        (or (cavc (balanced no))
            (cavc (complete_repair no))
            (and (cavc (other_repair yes)) (additional_repair (avv_repair no)))))
    =>
    (assert (cavc_outside yes))
)

(defrule inclusion-criteria-notmet
    (logical
        (or (initial_ph_exclusion yes) (cavc_outside yes))
        (or (cavc (other_repair no)) (additional_repair (avv_repair ?answer))))
    ?f1 <- (cavc_followup (meets_criteria unknown))
    ?f2 <- (inclusion (criteria_met unknown))
    =>
    (modify ?f1 (meets_criteria no))
    (modify ?f2 (criteria_met no))
)

(defrule inclusion-criteria-check
    (logical (pt_chara 1) (cavc_chara 1))
    ?f1 <- (cavc_followup (meets_criteria unknown))
    ?f2 <- (inclusion (criteria_met unknown))
    =>
    (modify ?f1 (meets_criteria possible))
    (modify ?f2 (criteria_met yes))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; INCLUSION CRITERIA STATUS REPORTING RULES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule possibly-eligible
    (inclusion (criteria_met yes))
    =>
    (printout t "___________" crlf)
    (printout t "Patient and CAVC criteria are met. The patient is POSSIBLY ELIGIBLE for the ACC algorithm." crlf)
    (assert (start_exclusion yes))
)

(defrule not-eligible-inclusion-ph
    (inclusion (criteria_met no))
    (initial_ph_exclusion yes)
    =>
    (printout t "The patient does not meet the initial inclusion criteria. Patient may be at risk for pulmonary hypertension." crlf)

    (assert (explain_initial_ph yes))
)

    (defrule explain_ph_gestational_age
    (explain_initial_ph yes)
    (prematurity (premie yes))
    (gestational_age (gest_age ?weeks))
    (test (>= ?weeks 25))
    (test (>= 32 ?weeks))
    =>
    (printout t "  Reason: gestational age at birth was "
                ?weeks " weeks (32 weeks or earlier)." crlf)
)

(defrule explain_ph_lung_disease
    (explain_initial_ph yes)
    (patient (lung_disease yes))
    =>
    (printout t "  Reason: significant lung disease before repair." crlf)
)

(defrule explain_ph_age_at_repair
    (explain_initial_ph yes)
    (cavc (sx_age no))
    =>
    (printout t "  Reason: repair occurred at 6 months of age or later." crlf)
)

(defrule not-eligible-inclusion-cavc
    (inclusion (criteria_met no))
    (cavc_outside yes)
    =>
    (printout t "CAVC characteristics fall outside the scope of the ACC recommendation algorithm." crlf)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; EXCLUSION CRITERIA RULES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule reading-input-exclusion
    (inclusion (criteria_met yes))
    (start_exclusion yes)
    (exclusion (criteria_met unknown))
    =>
    (printout t "Did the patient need extracorporeal membrane oxygenation (ECMO) following repair (yes or no)? ")
    (bind ?ecmo (read))
    (printout t "Was the patient extubated within 72 hours following surgery (yes or no)? ")
    (bind ?extubate (read))
    (assert (post_op (ecmo ?ecmo) (extubate ?extubate)))
)

(defrule reading_input_wean_ra
    (post_op (extubate yes))
    =>
    (printout t "Was the patient weaned to room air by 3-5 days following surgery (yes or no)? ")
    (bind ?wean_ra (read))
    (assert (room_air (wean_ra ?wean_ra)))
)

(defrule reading_input_ph_drugs_and_tubes
    (or (post_op (extubate no)) (room_air (wean_ra ?answer)))
    =>
    (printout t "Did the patient require inhaled nitric oxide or other pulmonary vasodilators to wean off oxygen (yes or no)? ")
    (bind ?ph_drugs (read))
    (printout t "Were the chest tubes removed within 5 days of surgery (yes or no)? ")
    (bind ?tubes (read))
    (assert (post_op_support (ph_drugs ?ph_drugs) (tubes ?tubes)))
)

(defrule reading_input_diuretics
    (post_op_support (tubes no))
    =>
    (printout t "Was the patient discharged on more than 2 diuretic agents (yes or no)? ")
    (bind ?diuretics (read))
    (assert (discharge_diuretics (diuretics ?diuretics)))
)

(defrule reading_input_discharge
    (or (post_op_support (tubes yes)) (discharge_diuretics (diuretics ?answer)))
    =>
    (printout t "Was the patient discharged on additional heart failure therapy (yes or no)? ")
    (bind ?hf_drugs (read))
    (printout t "Did the patient have a BNP prior to discharge (yes or no)? ")
    (bind ?discharge_bnp (read))
    (assert (discharge (hf_drugs ?hf_drugs) (discharge_bnp ?discharge_bnp)))
)

(defrule reading_input_bnp
    (discharge (discharge_bnp yes))
    =>
    (printout t "What was the BNP result (0-1000)? ")
    (bind ?bnp (read))
    (assert (bnp ?bnp))
)

(defrule postoperative_ph_findings
    (logical
        (or (post_op (ecmo yes)) (post_op (extubate no)) (post_op_support (ph_drugs yes))))
    =>
    (assert (likely_ph 1))
)

(defrule complicated_postoperative_course
    (logical
        (or (post_op (ecmo yes))
            (room_air (wean_ra no))
            (and (post_op_support (tubes no)) (discharge_diuretics (diuretics yes)))
            (discharge (hf_drugs yes))
            (and (discharge (discharge_bnp yes)) (bnp ?value)
                 (test (< 150 ?value)) (test (>= 1000 ?value)))))
    =>
    (assert (complicated_post_op yes))
)

(defrule exclusion_criteria_met_check
    (logical
        (inclusion (criteria_met yes))
        (or (likely_ph 1) (complicated_post_op yes))
        (or (discharge (discharge_bnp no))
            (and (discharge (discharge_bnp yes)) (bnp ?value)
                 (test (>= ?value 0)) (test (>= 1000 ?value)))))
    ?f1 <- (cavc_followup (meets_criteria possible))
    ?f2 <- (exclusion (criteria_met unknown))
    =>
    (modify ?f1 (meets_criteria no))
    (modify ?f2 (criteria_met yes))
)

(defrule exclusion_criteria_notmet_check
    (logical
        (inclusion (criteria_met yes))
        (post_op (ecmo no) (extubate yes))
        (room_air (wean_ra yes))
        (post_op_support (ph_drugs no))
        (or (post_op_support (tubes yes))
            (and (post_op_support (tubes no)) (discharge_diuretics (diuretics no))))
        (discharge (hf_drugs no))
        (or (discharge (discharge_bnp no))
            (and (discharge (discharge_bnp yes)) (bnp ?value)
                 (test (>= ?value 0)) (test (>= 150 ?value)))))
    ?f1 <- (cavc_followup (meets_criteria possible))
    ?f2 <- (exclusion (criteria_met unknown))
    =>
    (modify ?f1 (meets_criteria yes))
    (modify ?f2 (criteria_met no))
    (assert (post_op_chara 1))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; EXCLUSION CRITERIA STATUS REPORTING RULES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule not_eligible_exclusion
    (exclusion (criteria_met yes))
    (cavc_followup (meets_criteria no))
    =>
    (printout t "The patient does not meet the postoperative criteria for the ACC algorithm." crlf)

    (assert (explain_postop_exclusion yes))
)
    
    (defrule explain_ph_ecmo
    (explain_postop_exclusion yes)
    (post_op (ecmo yes))
    =>
    (printout t "  Postoperative PH screening finding: ECMO was required after repair." crlf)
)

(defrule explain_ph_extubation
    (explain_postop_exclusion yes)
    (post_op (extubate no))
    =>
    (printout t "  Postoperative PH screening finding: the patient was not extubated within 72 hours." crlf)
)

(defrule explain_ph_vasodilators
    (explain_postop_exclusion yes)
    (post_op_support (ph_drugs yes))
    =>
    (printout t "  Postoperative PH screening finding: inhaled nitric oxide or another pulmonary vasodilator was required to wean oxygen." crlf)
)


(defrule report_postoperative_ph_risk
    (exclusion (criteria_met yes))
    (at_risk_ph 1) (likely_ph 1)
    =>
    (printout t "Patient is at risk of post-operative pulmonary hypertension and follow-up guidance is outside the scope of the ACC recommendations." crlf)
)

(defrule report_complicated_postoperative_course
    (exclusion (criteria_met yes))
    (complicated_post_op yes)
    =>
    (printout t "Patient had a complicated post-operative course and follow-up guidance is outside the scope of the ACC recommendations." crlf)
)

(defrule eligible_for_rls
    (cavc_followup (meets_criteria yes))
    (pt_chara 1) (cavc_chara 1) (post_op_chara 1)
    =>
    (printout t "___________" crlf)
    (printout t "The patient is suitable for the ACC algorithm." crlf)
    (assert (start_rls yes))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; RESIDUAL LESION SCORE RULES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule reading_input_echo_quality
    (cavc_followup (meets_criteria yes))
    (start_rls yes)
    =>
    (printout t "Was the quality of the discharge echo poor, fair, good, or excellent? ")
    (bind ?quality_echo (read))
    (assert (discharge_echo (quality_echo ?quality_echo)))
)

(defrule poor_quality_echo
    (discharge_echo (quality_echo poor))
    =>
    (printout t "The residual lesion score was based on fair to excellent quality echos. Poor echo quality may bias the RLS. Do not rely on the score to establish follow-up." crlf)
)

(defrule reading_input_left_ventricle
    (or (discharge_echo (quality_echo fair)) (discharge_echo (quality_echo good))
        (discharge_echo (quality_echo excellent)))
    =>
    (printout t "Is LV function normal, mildly, moderately, or severely depressed (normal, mild, moderate, or severe)? ")
    (bind ?lv_fxn (read))
    (printout t "Is there left AV valve regurgitation (yes or no)? ")
    (bind ?lavv_reg (read))
    (assert (left_ventricle (lv_fxn ?lv_fxn) (lavv_reg ?lavv_reg)))
)

(defrule reading_input_lavv_reg_quant
    (left_ventricle (lavv_reg yes))
    =>
    (printout t "Is the left AV valve regurgitation trivial, mild, moderate, or severe? ")
    (bind ?lavv_reg_quant (read))
    (assert (left_av_valve (lavv_reg_quant ?lavv_reg_quant)))
)

(defrule reading_input_lavv_stenosis_and_right_ventricle
    (or (left_ventricle (lavv_reg no)) (left_av_valve (lavv_reg_quant ?grade)))
    =>
    (printout t "What is the left AV mean inflow gradient in mmHg (enter 0 to 25)? ")
    (bind ?lavv_stenosis (read))
    (assert (left_inflow (lavv_stenosis ?lavv_stenosis)))
    (printout t "Is RV function normal, mildly, moderately, or severely depressed (normal, mild, moderate, or severe)? ")
    (bind ?rv_fxn (read))
    (printout t "Is there right AV valve regurgitation (yes or no)? ")
    (bind ?ravv_reg (read))
    (assert (right_ventricle (rv_fxn ?rv_fxn) (ravv_reg ?ravv_reg)))
)

(defrule reading_input_ravv_reg_quant
    (right_ventricle (ravv_reg yes))
    =>
    (printout t "Is the right AV valve regurgitation trivial, mild, moderate, or severe? ")
    (bind ?ravv_reg_quant (read))
    (assert (right_av_valve (ravv_reg_quant ?ravv_reg_quant)))
)

(defrule reading_input_ravv_stenosis_and_asd
    (or (right_ventricle (ravv_reg no)) (right_av_valve (ravv_reg_quant ?grade)))
    =>
    (printout t "What is the right AV mean inflow gradient in mmHg (enter 0 to 25)? ")
    (bind ?ravv_stenosis (read))
    (assert (right_inflow (ravv_stenosis ?ravv_stenosis)))
    (printout t "Is there a residual atrial septal defect (yes or no)? ")
    (bind ?asd (read))
    (assert (atrial_septum (asd ?asd)))
)

(defrule reading_input_asd_size
    (atrial_septum (asd yes))
    =>
    (printout t "What is the residual ASD diameter in mm (enter 1 to 10)? ")
    (bind ?asd_size (read))
    (assert (atrial_defect_size (asd_size ?asd_size)))
)

(defrule reading_input_vsd
    (or (atrial_septum (asd no)) (atrial_defect_size (asd_size ?size)))
    =>
    (printout t "Is there a residual ventricular septal defect (yes or no)? ")
    (bind ?vsd (read))
    (assert (ventricular_septum (vsd ?vsd)))
)

(defrule reading_input_vsd_size
    (ventricular_septum (vsd yes))
    =>
    (printout t "What is the residual VSD diameter in mm (enter 1 to 10)? ")
    (bind ?vsd_size (read))
    (assert (ventricular_defect_size (vsd_size ?vsd_size)))
)

(defrule rls_1
    (logical
        (left_inflow (lavv_stenosis ?left_gradient))
        (test (>= ?left_gradient 0))
        (test (>= 6 ?left_gradient))

        (right_inflow (ravv_stenosis ?right_gradient))
        (test (>= ?right_gradient 0))
        (test (>= 6 ?right_gradient))

        (or (atrial_septum (asd no))
            (and (atrial_septum (asd yes))
                 (atrial_defect_size (asd_size ?asd_mm))
                 (test (>= ?asd_mm 1))
                 (test (>= 3 ?asd_mm))))

        (or (ventricular_septum (vsd no))
            (and (ventricular_septum (vsd yes))
                 (ventricular_defect_size (vsd_size ?vsd_mm))
                 (test (>= ?vsd_mm 1))
                 (test (>= 3 ?vsd_mm))))

        (or (left_ventricle (lv_fxn normal))
            (left_ventricle (lv_fxn mild)))

        (or (left_ventricle (lavv_reg no))
            (and (left_ventricle (lavv_reg yes))
                 (or (left_av_valve (lavv_reg_quant trivial))
                     (left_av_valve (lavv_reg_quant mild)))))

        (or (right_ventricle (rv_fxn normal))
            (right_ventricle (rv_fxn mild)))

        (or (right_ventricle (ravv_reg no))
            (and (right_ventricle (ravv_reg yes))
                 (or (right_av_valve (ravv_reg_quant trivial))
                     (right_av_valve (ravv_reg_quant mild)))))
    )
    =>
    (assert (residual_lesion_score (rls 1)))
)

(defrule rls_2
    (logical
        (left_inflow (lavv_stenosis ?left_gradient))
        (test (>= ?left_gradient 0))
        (test (>= 25 ?left_gradient))

        (right_inflow (ravv_stenosis ?right_gradient))
        (test (>= ?right_gradient 0))
        (test (>= 25 ?right_gradient))

        ; Wait for each defect answer and its measured size when present.
        (or (atrial_septum (asd no))
            (and (atrial_septum (asd yes))
                 (atrial_defect_size (asd_size ?asd_mm))
                 (test (>= ?asd_mm 1))
                 (test (>= 10 ?asd_mm))))

        (or (ventricular_septum (vsd no))
            (and (ventricular_septum (vsd yes))
                 (ventricular_defect_size (vsd_size ?vsd_mm))
                 (test (>= ?vsd_mm 1))
                 (test (>= 10 ?vsd_mm))))

        ; Any one of the following findings qualifies for RLS 2.
        (or
            (left_ventricle (lv_fxn moderate))
            (left_ventricle (lv_fxn severe))

            (and (left_ventricle (lavv_reg yes))
                 (or (left_av_valve (lavv_reg_quant moderate))
                     (left_av_valve (lavv_reg_quant severe))))

            (test (< 6 ?left_gradient))

            (right_ventricle (rv_fxn moderate))
            (right_ventricle (rv_fxn severe))

            (and (right_ventricle (ravv_reg yes))
                 (or (right_av_valve (ravv_reg_quant moderate))
                     (right_av_valve (ravv_reg_quant severe))))

            (test (< 6 ?right_gradient))

            (and (atrial_septum (asd yes))
                 (atrial_defect_size (asd_size ?asd_mm))
                 (test (< 3 ?asd_mm)))

            (and (ventricular_septum (vsd yes))
                 (ventricular_defect_size (vsd_size ?vsd_mm))
                 (test (< 3 ?vsd_mm)))
        )
    )
    =>
    (assert (residual_lesion_score (rls 2)))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; FINAL RESIDUAL LESION SCORE REPORTING
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule follow_up_rls_1
    (residual_lesion_score (rls 1))
    =>
    (printout t "___________" crlf)
    (printout t "Residual lesion score (RLS) = 1." crlf)
    (printout t "Clinic visits every 3-6 months until 1 year after discharge." crlf)
    (printout t "Echocardiogram and electrocardiogram at these visits." crlf)
    (assert (rls_reported yes))
)

(defrule follow_up_rls_2
    (residual_lesion_score (rls 2))
    =>
    (printout t "___________" crlf)
    (printout t "Residual lesion score (RLS) = 2." crlf)
    (printout t "Clinic visits every 2-3 months until 1 year after discharge." crlf)
    (printout t "Echocardiogram and electrocardiogram at these visits." crlf)
    (assert (rls_reported yes))
)

(defrule endocarditis_prophylaxis
    (logical
        (or (atrial_septum (asd yes))
            (ventricular_septum (vsd yes))))
    =>
    (assert (endocarditis_prophylaxis yes))
)

(defrule report_endocarditis_prophylaxis
    (rls_reported yes)
    (endocarditis_prophylaxis yes)
    =>
    (printout t "Residual ASD or VSD present. Confirm its location relative to the repair." crlf)
    (printout t "If the shunt is at or adjacent to a prosthetic patch or device, "
                "antibiotic prophylaxis is reasonable before qualifying dental procedures." crlf)
)
