#lang racket

(require racket/date
         racket/format
         racket/string
         racket/list
	 csv-reading
	 csv-writing)

;; Compatibility for string-blank?
(define (string-blank? s)
  (or (string=? s "")
      (regexp-match? #px"^\\s*$" s)))


;; ------------------------------
;; Data models
;; ------------------------------
;;(struct expense  (id date amount method supplier category note) #:transparent)
;;(struct supplier (id name phone account)                         #:transparent)

;; ------------------------------
;; Database handling
;; ------------------------------
(define suppliers-file "lipabill-suppliers.csv")
(define expenses-file "lipabill-expenses.csv")

(define (write-out-csv data filename-out)
  (call-with-output-file filename-out #:exists 'truncate
    (lambda (out)
      (display-table data out))))

(define (load-suppliers)
  (if (file-exists? suppliers-file)
      (csv->list (open-input-file suppliers-file))
      (list (list "name" "phone" "account"))))

(define (load-expenses)
  (if (file-exists? expenses-file)
      (csv->list (open-input-file expenses-file))
      (list (list "date" "amount" "method" "supplier" "category" "note"))))

;; ------------------------------
;; Prompt helper
;; ------------------------------
(define (prompt msg [default ""])
  (display (format "~a: " msg))
  (flush-output)
  (define input (read-line))
  (if (string-blank? input)
      default
      input))

;; ------------------------------
;; Supplier functions
;; ------------------------------
(define (add-supplier-cli)
  (define suppliers (load-suppliers))
  (printf "\n-- Add Supplier --\n")
  (define name    (prompt "Name"))
  (define phone   (prompt "Phone"))
  (define account (prompt "Account/Paybill"))
  (define new-suppliers (append suppliers (list (list name phone account))))
  (write-out-csv new-suppliers suppliers-file)
  (printf "✅ Added supplier ~a ~a ~a \n" name phone account))

(define (list-suppliers)
  (define suppliers (load-suppliers))
  (printf "\n-- Suppliers --\n")
  (for ([supplier suppliers])
    (for ([item supplier])
      (printf "| ~a " item))
    (printf "|\n")))

;; ------------------------------
;; Expense functions
;; ------------------------------
(define (add-expense-cli)
  (define expenses (load-expenses))
  (printf "\n-- Add Expense --\n")
  (define date (prompt "Date YYYY-MM-DD" (format "~a-~a-~a" (date-year (current-date)) (date-month (current-date)) (date-day (current-date)))))
  (define amount-str (prompt "Amount (e.g., 1200.50)"))
  (define amount (string->number amount-str))
  (when (or (not amount) (negative? amount))
    (error 'add-expense "Amount must be a positive number"))
  (define method (string-downcase (prompt "Method (cash/mpesa/airtel/tkash)" "cash")))
  (define supplier-name (prompt "Supplier name (leave blank if none)" ""))
  (define category (prompt "Category (e.g., Inventory, Transport)" "General"))
  (define note (prompt "Note" ""))
  (define new-expenses (append expenses (list (list date amount method supplier-name category note))))
  (write-out-csv new-expenses expenses-file)
  (printf "✅ Added expense ~a ~a to ~a (~a)\n"
           date amount supplier-name method))

(define (list-expenses)
  (define expenses (load-expenses))
  (printf "\n-- Expenses --\n")
  (for ([expense expenses])
    (for ([item expense])
      (printf "| ~a " item))
    (printf "|\n")))

;; ------------------------------
;; CLI Loop
;; ------------------------------
(define (main)
  (let loop ()
    (printf "\nLipabill CLI — choose an option:\n")
    (printf "1) Add supplier\n")
    (printf "2) List suppliers\n")
    (printf "3) Add expense\n")
    (printf "4) List expenses\n")
    (printf "0) Exit\n")
    (define choice (prompt "Enter choice" "0"))
    (define D* 
      (case (string->number choice)
        [(1) (add-supplier-cli)]
        [(2) (list-suppliers)]
        [(3) (add-expense-cli)]
        [(4) (list-expenses)]
        [(0) (begin (printf "Exiting...\n") (exit 0))]
        [else (begin (printf "Invalid choice\n") (loop))]))
    (loop)))

;; ------------------------------
;; Start program
;; ------------------------------
(main)
