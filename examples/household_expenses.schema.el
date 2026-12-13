;;; household_expenses.schema.el --- Schema of the household expenses example  -*- lexical-binding: t; no-byte-compile: t; -*-

;; The table of household expenses of the manual's first session and
;; of Example 5.1, with the computed column of the first session's
;; last section.  Built, with its rows, by `tabularium-examples-build'.

(require 'tabularium)

(tabularium-define-schema "expenses"
  :file "~/tabularium-examples/household_expenses.db"
  :label "Expenses"
  :columns
  '((:name row_id :type integer :label "<id>" :pk t :auto-primary t
     :width 5)
    (:name date :type date :label "Date" :required t :default today
     :width 12)
    (:name month :type text :label "Month" :width 8
     :computed (tabularium-compute (substr date 1 7)))
    (:name category :type choice :label "Category" :width 12
     :choice ("Food" "Transport" "Utilities" "Other"))
    (:name amount :type number :label "Amount" :required t
     :decimals 2 :width 10)
    (:name note :type text :label "Note" :width 30
     :complete historical))
  :quick-entry-columns '(date category amount)
  :default-sort 'desc
  :views
  '((:label "Large"
     :filter "amount > 100"
     :sort ((amount . desc))))
  :highlight
  '((:scope cell :column amount :built-in compare
     :op ">" :operand "100" :face tabularium-highlight-bg-red)))

;;; household_expenses.schema.el ends here
