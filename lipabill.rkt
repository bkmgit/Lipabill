#lang racket

(require racket/date
         racket/format
         racket/string
         racket/list
	 db)

;; Compatibility for string-blank?
(define (string-blank? s)
  (or (string=? s "")
      (regexp-match? #px"^\\s*$" s)))


;; ------------------------------
;; Data models
;; ------------------------------
;(struct expense  (id date amount method supplier category note) #:transparent)
;(struct supplier (id name phone account)                         #:transparent)
;(struct db       (expenses suppliers next-expense-id next-supplier-id) #:transparent)

;; ------------------------------
;; Database handling
;; ------------------------------
(define db-file "lipabill-data.db")

(define (init-db)
  (define lpdb (sqlite3-connect #:database db-file #:mode 'create))
  (query-exec lpdb
    "CREATE TABLE suppliers (id INTEGER PRIMARY KEY, name TEXT, phone TEXT, account_or_paybill TEXT)")
  (query-exec lpdb
    "CREATE TABLE expenses (id INTEGER PRIMARY KEY, date TEXT, amount DECIMAL,
                            payment_method TEXT, supplier_name TEXT, category TEXT, note TEXT)")
  (disconnect lpdb))

(define (save-db table data-list)
  (cond
    [(not (file-exists? db-file))
      (init-db)])
  (define lpdb (sqlite3-connect #:database db-file #:mode 'read/write))
  (cond
    [(eq? table "suppliers")
     (query-exec lpdb
		 "INSERT INTO suppliers (name, phone, account_or_paybill) VALUES ($1, $2, $3)"
		 (list-ref data-list 0) (list-ref data-list 1) (list-ref data-list 2))]
    [(eq? table "expenses")
     (query-exec lpdb
		 "INSERT INTO expenses (date, amount, payment_method, supplier_name, category, note)
		  VALUES ($1, $2, $3, $4, $5, $6)"
		 (list-ref data-list 0) (list-ref data-list 1) (list-ref data-list 2)
		 (list-ref data-list 3) (list-ref data-list 4) (list-ref data-list 5))])
  (disconnect lpdb))

(define (load-db table)
  (cond
    [(not (file-exists? db-file))
      (init-db)])
  (define lpdb (sqlite3-connect #:database db-file #:mode 'read-only))
 (cond
   [(eq? table "suppliers")
      (define results
	(query-rows lpdb "SELECT * FROM suppliers"))
      (printf "| id   |   Name    |   Phone   | Account/Paybill |\n")
      (for ([row results])
            (printf "| ~a | ~a | ~a | ~a |\n"
                (vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (vector-ref row 3) ))]
    [(eq? table "expenses")
      (define results
        (query-rows lpdb "SELECT * FROM expenses"))
      (printf "| id   | date | amount | payment method | supplier name | category | note |\n")
      (for ([row results])
            (printf "| ~a | ~a | ~a | ~a | ~a | ~a | ~a |\n"
		(vector-ref row 0) (vector-ref row 1) (vector-ref row 2) (vector-ref row 3) 
		(vector-ref row 4) (vector-ref row 5) (vector-ref row 6) ))])
  (disconnect lpdb))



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
  (printf "\n-- Add Supplier --\n")
  (define name    (prompt "Name"))
  (define phone   (prompt "Phone"))
  (define account (prompt "Account/Paybill"))
  (define supplier (list name phone account))
  (save-db "suppliers" supplier)
  (printf "✅ Saved supplier ~a | ~a | ~a |\n" name phone account))

(define (list-suppliers)
  (printf "\n-- Suppliers --\n")
  (load-db "suppliers"))

;; ------------------------------
;; Expense functions
;; ------------------------------
(define (add-expense-cli)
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
  (define expense (list date amount method supplier-name category note))
  (save-db "expenses" expense)
  (printf "✅ Saved expense  ~a ~a to ~a (~a)\n"
           date amount supplier-name method))

(define (list-expenses)
  (printf "\n-- Expenses --\n")
  (load-db "expenses"))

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
