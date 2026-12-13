;;; operations_log.schema.el --- Schema of the operations log example  -*- lexical-binding: t; no-byte-compile: t; -*-

;; The log of operations from which the manual draws its examples of
;; foreign keys, computed columns, hand order, autofill, joins, and pivot
;; tables.  Every patient, surgeon, and record in it is fictitious.
;; Built, with its rows, by `tabularium-examples-build'.

(require 'tabularium)

(tabularium-define-schema "cases"
  :file "~/tabularium-examples/operations_log.db"
  :label "Cases"
  ;; No. numbers the cases already, as Case and No. or Case and Part
  ;; number the procedures and specimens; an ordinal beside them
  ;; would be a second count that means nothing.
  :ordinal nil
  ;; A case is named by its number, as Edit No. 62, rather than its key.
  :display-column 'case_no
  :columns
  '((:name case_id :label "ID" :type integer :pk t :auto-primary t :width 4 :aux t)
    (:name case_no :label "No." :type integer :width 4
     :computed (tabularium-compute (sequence :by op_date)))
    (:name op_date :label "Date" :type date :required t :default today :width 10)
    (:name patient_id :label "Patient" :type integer :required t :width 6 :aux t
     :fk (:schema "patients" :on-delete restrict :display (name mrn)))
    (:name patient :label "Patient" :type text :width 22
     :computed (tabularium-compute (parent patient_id name)))
    (:name age :label "Age" :type integer :width 3
     :computed (tabularium-compute (age (parent patient_id birth_date) op_date)))
    (:name surgeon_id :label "Surgeon" :type integer :required t :width 6 :aux t
     :fk (:schema "surgeons" :on-delete restrict :display name))
    (:name surgeon :label "Surgeon" :type text :width 14
     :computed (tabularium-compute (parent surgeon_id name)))
    (:name indication :label "Indication" :type text :width 30 :complete historical)
    (:name approach :label "Approach" :type choice :width 12
     :choice ("Open" "Laparoscopic" "Robotic") :default "Open")
    (:name urgency :label "Urgency" :type choice :width 9
     :choice ("Elective" "Urgent" "Emergent") :default "Elective")
    (:name asa :label "ASA" :type integer :width 3)
    (:name ebl :label "EBL" :type integer :width 5)
    (:name los :label "LOS" :type integer :width 4)
    (:name long_stay :label "Long stay" :type text :width 9
     :computed (tabularium-compute (if (> los 7) "yes" "no")))
    (:name n_procedures :label "Proc" :type integer :width 4
     :computed (tabularium-compute (children "procedures")))
    (:name nodes :label "Nodes" :type integer :width 5
     :computed (tabularium-compute (children "procedures" :sum nodes_removed)))
    (:name n_complications :label "Comp" :type integer :width 4
     :computed (tabularium-compute (children "complications")))
    (:name worst_grade :label "Clavien-Dindo" :type text :width 5
     :computed (tabularium-compute (children "complications" :max grade)))
    (:name op_note :label "Note" :type text :width 10 :long t :long-mode org-mode))
  :quick-entry-columns '(op_date patient_id surgeon_id indication approach)
  :default-sort '((case_no . desc))
  :views
  '((:label "Long stays"
     :filter "los > 7"
     :sort ((los . desc)))
    (:label "Robotic"
     :filter "approach = 'Robotic'"
     :sort ((case_no . desc))))
  :highlight
  '((:scope cell :column los :built-in compare
     :op ">" :operand "7" :face tabularium-highlight-bg-yellow)
    (:scope cell :column worst_grade
     :test (lambda (value _row) (member value '("IIIa" "IIIb" "IVa" "IVb" "V")))
     :face tabularium-highlight-bg-red)))

(tabularium-define-schema "procedures"
  :file "~/tabularium-examples/operations_log.db"
  :label "Procedures"
  :ordinal nil
  :columns
  '((:name procedure_id :label "ID" :type integer :pk t :auto-primary t :width 4 :aux t)
    (:name case_id :label "Case ID" :type integer :required t :width 4 :aux t
     :fk (:schema "cases" :on-delete cascade :display (case_no op_date indication)))
    (:name case_no :label "Case" :type integer :width 4
     :computed (tabularium-compute (parent case_id case_no)))
    (:name procedure_no :label "No." :type integer :width 3
     :computed (tabularium-compute (sequence case_id)))
    (:name rank :label "Order" :type integer :width 5 :aux t)
    (:name op_date :label "Date" :type date :width 10
     :computed (tabularium-compute (parent case_id op_date)))
    (:name name :label "Procedure" :type text :required t :width 34 :complete historical)
    (:name site :label "Site" :type text :width 12 :complete historical
     :autofill name)
    (:name subsite :label "Subsite" :type text :width 16 :complete historical
     :autofill name)
    (:name nodes_removed :label "Nodes" :type integer :width 5)
    (:name notes :label "Notes" :type text :width 24))
  :order-column 'rank
  :order-within '(case_id)
  :default-sort '((case_no . desc) (rank . asc)))

(tabularium-define-schema "specimens"
  :file "~/tabularium-examples/operations_log.db"
  :label "Specimens"
  :ordinal nil
  :columns
  '((:name specimen_id :label "ID" :type integer :pk t :auto-primary t :width 4 :aux t)
    (:name case_id :label "Case ID" :type integer :required t :width 4 :aux t
     :fk (:schema "cases" :on-delete cascade :display (case_no op_date indication)))
    (:name case_no :label "Case" :type integer :width 4
     :computed (tabularium-compute (parent case_id case_no)))
    (:name part :label "Part" :type text :width 4
     :computed (tabularium-compute (letter (sequence case_id))))
    (:name rank :label "Order" :type integer :width 5 :aux t)
    (:name procedure_id :label "Procedure" :type integer :width 4 :aux t
     :fk (:schema "procedures" :on-delete set-null
          :display (procedure_no name site) :scope (case_id)))
    (:name procedure_no :label "Proc" :type integer :width 4
     :computed (tabularium-compute (parent procedure_id procedure_no)))
    (:name site :label "Site" :type text :width 12 :complete historical
     :autofill (parent procedure_id site))
    (:name histology :label "Histology" :type text :width 34 :complete historical)
    (:name size_cm :label "Size" :type number :decimals 1 :width 5)
    (:name margins :label "Margins" :type choice :width 7 :choice ("R0" "R1" "R2")))
  :order-column 'rank
  :order-within '(case_id)
  :default-sort '((case_no . desc) (rank . asc)))

(tabularium-define-schema "complications"
  :file "~/tabularium-examples/operations_log.db"
  :label "Complications"
  :columns
  '((:name complication_id :label "ID" :type integer :pk t :auto-primary t :width 4 :aux t)
    (:name case_id :label "Case ID" :type integer :required t :width 4 :aux t
     :fk (:schema "cases" :on-delete cascade :display (case_no op_date indication)))
    (:name case_no :label "Case" :type integer :width 4
     :computed (tabularium-compute (parent case_id case_no)))
    (:name complication :label "Complication" :type text :required t :width 30
     :complete (:type union
                :sources (historical
                          (:type vocabulary
                           :values ("Anastomotic leak" "Atrial fibrillation" "Chyle leak"
                                    "Delayed gastric emptying" "Hemorrhage" "Ileus"
                                    "Pancreatic fistula, grade B" "Pneumonia"
                                    "Post-hepatectomy liver failure" "SSI, organ/space"
                                    "SSI, superficial" "Urinary tract infection")))))
    (:name grade :label "Clavien-Dindo" :type choice :width 6
     :choice ("I" "II" "IIIa" "IIIb" "IVa" "IVb" "V")
     :complete (related complication) :autofill complication)
    (:name pod :label "POD" :type integer :width 4)
    (:name treatment :label "Treatment" :type text :width 30
     :complete (related complication) :autofill complication))
  :default-sort '((case_no . desc) (complication_id . asc))
  :highlight
  '((:scope cell :column grade
     :test (lambda (value _row) (member value '("IIIa" "IIIb" "IVa" "IVb" "V")))
     :face tabularium-highlight-bg-red)))

(tabularium-define-schema "patients"
  :file "~/tabularium-examples/operations_log.db"
  :label "Patients"
  :columns
  '((:name patient_id :label "ID" :type integer :pk t :auto-primary t :width 4)
    (:name name :label "Name" :type text :required t :width 22)
    (:name mrn :label "MRN" :type text :required t :unique t :width 8
     :pattern "[0-9]\\{7\\}"
     :pattern-help "A medical record number has seven digits"
     :validate (lambda (value)
                 (and (equal value "0000000")
                      "The number 0000000 is reserved")))
    (:name birth_date :label "Born" :type date :width 10)
    (:name sex :label "Sex" :type choice :width 3 :choice ("F" "M"))
    (:name height_m :label "Height" :type number :decimals 2 :width 6)
    (:name weight_kg :label "Weight" :type number :decimals 1 :width 6)
    (:name bmi :label "BMI" :type number :decimals 1 :width 5
     :computed (tabularium-compute (round (/ weight_kg (* height_m height_m)) 1)))
    (:name n_cases :label "Cases" :type integer :width 5
     :computed (tabularium-compute (children "cases"))))
  :default-sort '((name . asc)))

(tabularium-define-schema "surgeons"
  :file "~/tabularium-examples/operations_log.db"
  :label "Surgeons"
  :columns
  '((:name surgeon_id :label "ID" :type integer :pk t :auto-primary t :width 4)
    (:name name :label "Name" :type text :required t :width 16)
    (:name specialty :label "Specialty" :type choice :width 18
     :choice ("Surgical oncology" "Hepatobiliary" "Colorectal"))
    (:name n_cases :label "Cases" :type integer :width 5
     :computed (tabularium-compute (children "cases")))))

(tabularium-define-schema "join_l_cases_patients"
  :file "~/tabularium-examples/operations_log.db"
  :label "[J] Cases ⟕ Patients"
  :read-only t
  :join '((:table "cases" :columns (case_id op_date indication))
          (:table "patients" :columns (name mrn)
           :on (patient_id patient_id) :join-type left)))

(tabularium-define-schema "pivot_cases_by_surgeon_year"
  :file "~/tabularium-examples/operations_log.db"
  :label "[P] Cases by Surgeon, Date (year) × Approach"
  :read-only t
  :pivot '(:source "cases"
           :rows (surgeon_id (op_date :by year))
           :across approach
           :values ("Open" "Laparoscopic" "Robotic")
           :measures ((:count) (:sum ebl) (:mean los))
           :totals t))

(tabularium-define-table-order "cases" "procedures" "specimens" "complications"
                               "patients" "surgeons"
                               "join_l_cases_patients" "pivot_cases_by_surgeon_year")

;;; operations_log.schema.el ends here
