;;; Helpers

(define (sub new old v)
  (cond
   [(equal? v old)
    new]

   [(pair? v)
    (cons (sub new old (car v))
	  (sub new old (cdr v)))]

   [else
    v]))

(define (in? x v)
  (or (equal? x v)
      (and (pair? v)
	   (or (in? (car v))
	       (in? (cdr v))))))

(define (pipe v . fs)
  (if (null? fs)
      v
      (apply pipe (cons ((car fs) v) (cdr fs)))))

(define (string-join sep strs)
  (cond
   [(string? strs)
    strs]

   [(null? strs)
    ""]

   [(null? (cdr strs))
    (car strs)]

   [else
    (string-append (car strs)
		   sep
		   (string-join sep (cdr strs)))]))

(define (show v)
  (cond
   ;; Expressions

   [(Expr.Int? v)
    (format #f "~a" (Expr.Int.getValue v))]

   [(Expr.Var? v)
    (format #f "~a" (Expr.Var.getName v))]

   [(Expr.Lam? v)
    (format #f
	    "(\\~a . ~a)"
	    (pipe v Expr.Lam.getParam show)
	    (pipe v Expr.Lam.getBody show))]

   [(Expr.App? v)
    (format #f
	    "(~a ~a)"
	    (pipe v Expr.App.getFunc show)
	    (pipe v Expr.App.getArg show))]

   [(Expr.Ann? v)
    (format #f
	    "(~a : ~a)"
	    (pipe v Expr.Ann.getExpr show)
	    (pipe v Expr.Ann.getType show))]

   ;; Types

   [(Type.Int? v)
    "Int"]

   [(Type.Var? v)
    (format #f "~a" (Type.Var.getName v))]

   [(Type.EVar? v)
    (format #f "'~a" (Type.EVar.getName v))]

   [(Type.Forall? v)
    (format #f
	    "(forall ~a . ~a)"
	    (pipe v Type.Forall.getVar show)
	    (pipe v Type.Forall.getType show))]

   [(Type.Arr? v)
    (format #f
	    "(~a -> ~a)"
	    (pipe v Type.Arr.getLhs show)
	    (pipe v Type.Arr.getRhs show))]

   ;; Judgements

   [(Judgement.Bind? v)
    (format #f
	    "~a : ~a"
	    (pipe v Judgement.Bind.getExpr show)
	    (pipe v Judgement.Bind.getType show))]

   [(Judgement.Sub? v)
    (format #f
	    "~a <: ~a"
	    (pipe v Judgement.Sub.getLhs show)
	    (pipe v Judgement.Sub.getRhs show))]

   [(Judgement.Check? v)
    (format #f
	    "~a <= ~a"
	    (pipe v Judgement.Check.getExpr show)
	    (pipe v Judgement.Check.getType show))]

   [(Judgement.Infer? v)
    (format #f
	    "~a => ~a && ~a"
	    (pipe v Judgement.Infer.getExpr show)
	    (pipe v Judgement.Infer.getVar show)
	    (pipe v Judgement.Infer.getThen show))]

   [(Judgement.App? v)
    (format #f
	    "(~a * ~a) => ~a && ~a"
	    (pipe v Judgement.App.getType show)
	    (pipe v Judgement.App.getExpr show)
	    (pipe v Judgement.App.getVar show)
	    (pipe v Judgement.App.getThen show))]

   [(Worklist? v)
    (string-join " |- " (map show (reverse v)))]

   [else
    (errorf 'show
	    "Could not show ~a"
	    v)]))

(define (print v)
  (format #t
	  "~a\n"
	  (show v)))

;;; Expressions

(define (Expr? v)
  (or (Expr.Int? v)
      (Expr.Var? v)
      (Expr.Lam? v)
      (Expr.App? v)
      (Expr.Ann? v)))

(define (Expr.Int? v)
  (and (pair? v)
       (equal? (car v) 'Expr.Int)))
(define (Expr.Int value)
  (assert (integer? value))
  (list 'Expr.Int value))
(define Expr.Int.getValue cadr)

(define (Expr.Var? v)
  (and (pair? v)
       (equal? (car v) 'Expr.Var)))
(define (Expr.Var name)
  (assert (string? name))
  (list 'Expr.Var name))
(define Expr.Var.getName cadr)

(define (Expr.Lam? v)
  (and (pair? v)
       (equal? (car v) 'Expr.Lam)))
(define (Expr.Lam param body)
  (assert (Expr.Var? param))
  (assert (Expr? body))
  (list 'Expr.Lam param body))
(define Expr.Lam.getParam cadr)
(define Expr.Lam.getBody caddr)

(define (Expr.App? v)
  (and (pair? v)
       (equal? (car v) 'Expr.App)))
(define (Expr.App func arg)
  (assert (Expr? func))
  (assert (Expr? arg))
  (list 'Expr.App func arg))
(define Expr.App.getFunc cadr)
(define Expr.App.getArg caddr)

(define (Expr.Ann? v)
  (and (pair? v)
       (equal? (car v) 'Expr.Ann)))
(define (Expr.Ann expr type)
  (assert (Expr? expr))
  (assert (Type? type))
  (list 'Expr.Ann expr type))
(define Expr.Ann.getExpr cadr)
(define Expr.Ann.getType caddr)

;;; Types

(define (Type? v)
  (or (Type.Int? v)
      (Type.Var? v)
      (Type.EVar? v)
      (Type.Forall? v)
      (Type.Arr? v)))
(define (Type.freeVars v)
  (letrec ([visit
	    (lambda (t binders)
	      (cond
	       [(Type.Int? v)
		'()]

	       [(Type.Var? v)
		(if (in? v binders)
		    '()
		    (list v))]

	       [(Type.EVar? v)
		(if (in? v binders)
		    '()
		    (list v))]

	       [(Type.Forall? v)
		(visit (Type.Forall.getType v)
		       (cons (Type.Forall.getVar v) binders))]

	       [(Type.Arr? v)
		(append (visit (Type.Arr.getLhs v) binders)
			(visit (Type.Arr.getRhs v) binders))]))])
    (visit v '())))


(define (Type.Int? v)
  (equal? v Type.Int))
(define Type.Int 'Type.Int)

(define (Type.Var? v)
  (and (pair? v)
       (equal? (car v) 'Type.Var)))
(define (Type.Var name)
  (assert (string? name))
  (list 'Type.Var name))
(define Type.Var.getName cadr)
(define _Type.Var.state (list 0))
(define (Type.Var.fresh name)
  (let ([state _Type.Var.state])
    (set-car! state (1+ (car state)))
    (Type.Var (format #f
		      "~a:~a"
		      name
		      (car state)))))

(define (Type.EVar? v)
  (and (pair? v)
       (equal? (car v) 'Type.EVar)))
(define (Type.EVar name)
  (assert (string? name))
  (list 'Type.EVar name))
(define Type.EVar.getName cadr)
(define _Type.EVar.state (list 0))
(define (Type.EVar.fresh name)
  (let ([state _Type.EVar.state])
    (set-car! state (1+ (car state)))
    (Type.EVar (format #f
		       "~a:~a"
		       name
		       (car state)))))

(define (Type.Forall? v)
  (and (pair? v)
       (equal? (car v) 'Type.Forall)))
(define (Type.Forall var type)
  (assert (Type.Var? var))
  (assert (Type? type))
  (list 'Type.Forall var type))
(define Type.Forall.getVar cadr)
(define Type.Forall.getType caddr)

(define (Type.Arr? v)
  (and (pair? v)
       (equal? (car v) 'Type.Arr)))
(define (Type.Arr lhs rhs)
  (assert (Type? lhs))
  (assert (Type? rhs))
  (list 'Type.Arr lhs rhs))
(define Type.Arr.getLhs cadr)
(define Type.Arr.getRhs caddr)

;;; Judgements

(define (Judgement? v)
  (or (Judgement.Bind? v)
      (Judgement.Sub? v)
      (Judgement.Check? v)
      (Judgement.Infer? v)
      (Judgement.App? v)))

(define (Judgement.Bind? v)
  (and (pair? v)
       (equal? (car v) 'Judgement.Bind)))
(define (Judgement.Bind expr type)
  (assert (Expr? expr))
  (assert (Type? type))
  (list 'Judgement.Bind expr type))
(define Judgement.Bind.getExpr cadr)
(define Judgement.Bind.getType caddr)

(define (Judgement.Sub? v)
  (and (pair? v)
       (equal? (car v) 'Judgement.Sub)))
(define (Judgement.Sub lhs rhs)
  (assert (Type? lhs))
  (assert (Type? rhs))
  (list 'Judgement.Sub lhs rhs))
(define Judgement.Sub.getLhs cadr)
(define Judgement.Sub.getRhs caddr)

(define (Judgement.Check? v)
  (and (pair? v)
       (equal? (car v) 'Judgement.Check)))
(define (Judgement.Check expr type)
  (assert (Expr? expr))
  (assert (Type? type))
  (list 'Judgement.Check expr type))
(define Judgement.Check.getExpr cadr)
(define Judgement.Check.getType caddr)

(define (Judgement.Infer? v)
  (and (pair? v)
       (equal? (car v) 'Judgement.Infer)))
(define (Judgement.Infer expr var then)
  (assert (Expr? expr))
  (assert (Type.Var? var))
  (assert (Judgement? then))
  (list 'Judgement.Infer expr var then))
(define Judgement.Infer.getExpr cadr)
(define Judgement.Infer.getVar caddr)
(define Judgement.Infer.getThen cadddr)

(define (Judgement.App? v)
  (and (pair? v)
       (equal? (car v) 'Judgement.App)))
(define (Judgement.App type expr var then)
  (assert (Type? type))
  (assert (Expr? expr))
  (assert (Type.Var? var))
  (assert (Judgement? then))
  (list 'Judgement.App type expr var then))
(define Judgement.App.getType cadr)
(define Judgement.App.getExpr caddr)
(define Judgement.App.getVar cadddr)
(define (Judgement.App.getThen j) (car (cddddr j)))

;;; Worklist

(define Worklist? list?)
(define (Worklist.lookupBinding expr wl)
  (let ([bindings (filter (lambda (b)
			    (and (Judgement.Bind? b)
				 (equal? (Judgement.Bind.getExpr b) expr)))
			  wl)])
    (if bindings
	(Judgement.Bind.getType (car bindings))
	#f)))

(define (Worklist.reduce wl)
  (if (null? wl)
      wl
      (let ([top (car wl)]
	    [rest (cdr wl)])
	(cond
	 ;; Rule 1
	 [(Type.Var? top)
	  rest]

	 ;; Rule 2
	 [(Type.EVar? top)
	  rest]

	 ;; Rule 3
	 [(Judgement.Bind? top)
	  rest]

	 [(Judgement.Sub? top)
	  (let ([lhs (Judgement.Sub.getLhs top)]
		[rhs (Judgement.Sub.getRhs top)])
	    (cond
	     ;; Rule 4
	     [(and (Type.Int? lhs)
		   (Type.Int? rhs))
	      rest]

	     ;; Rule 5
	     [(and (Type.Var? lhs)
		   (Type.Var? rhs)
		   (equal? lhs rhs))
	      rest]

	     ;; Rule 6
	     [(and (Type.EVar? lhs)
		   (Type.EVar? rhs)
		   (equal? lhs rhs))
	      rest]

	     ;; Rule 7
	     [(and (Type.Arr? lhs)
		   (Type.Arr? rhs))
	      `(,(Judgement.Sub (Type.Arr.getLhs rhs) (Type.Arr.getLhs lhs))
		,(Judgement.Sub (Type.Arr.getRhs lhs) (Type.Arr.getRhs rhs))
		.
		,rest)]

	     ;; Rule 8
	     [(and (Type.Forall? lhs)
		   (not (Type.Forall? rhs)))
	      (let ([v (Type.EVar.fresh "a")])
		`(,(Judgement.Sub (sub v
				       (Type.Forall.getVar lhs)
				       (Type.Forall.getType lhs))
				  rhs)
		  ,v
		  .
		  ,rest))]

	     ;; Rule 9
	     [(Type.Forall? rhs)
	      `(,(Judgement.Sub lhs (Type.Forall.getType rhs))
		,(Type.Forall.getVar rhs)
		.
		,rest)]

	     ;; Rule 10
	     [(and (Type.EVar? lhs)
		   (Type.Arr? rhs)
		   (member lhs rest)
		   (not (in? lhs (Type.freeVars (Type.Arr.getLhs rhs))))
		   (not (in? lhs (Type.freeVars (Type.Arr.getRhs rhs)))))
	      (let* ([v1 (Type.EVar.fresh "a1")]
		     [v2 (Type.EVar.fresh "a2")]
		     [f (Type.Arr v1 v2)])
		(sub f
		     lhs
		     `(,(Judgement.Sub f rhs)
		       ,v2
		       ,v1
		       .
		       ,(remove lhs rest))))]

	     ;; Rule 11
	     [(and (Type.Arr? lhs)
		   (Type.EVar? rhs)
		   (member rhs rest)
		   (not (in? rhs (Type.freeVars (Type.Arr.getLhs lhs))))
		   (not (in? rhs (Type.freeVars (Type.Arr.getRhs lhs)))))
	      (let* ([v1 (Type.EVar.fresh "a1")]
		     [v2 (Type.EVar.fresh "a2")]
		     [f (Type.Arr v1 v2)])
		(sub f
		     rhs
		     `(,(Judgement.Sub lhs f)
		       ,v2
		       ,v1
		       .
		       ,(remove rhs rest))))]

	     ;; Rule 12
	     [(and (Type.EVar? lhs)
		   (Type.EVar? rhs)
		   (member rhs rest)
		   (member lhs (member rhs rest)))
	      (sub lhs rhs (remove rhs rest))]

	     ;; Rule 13
	     [(and (Type.EVar? lhs)
		   (Type.EVar? rhs)
		   (member lhs rest)
		   (member rhs (member lhs rest)))
	      (sub rhs lhs (remove lhs rest))]

	     ;; Rule 14
	     [(and (Type.Var? lhs)
		   (Type.EVar? rhs)
		   (member rhs rest)
		   (member lhs (member rhs rest)))
	      (sub lhs rhs (remove rhs rest))]

	     ;; Rule 15
	     [(and (Type.EVar? lhs)
		   (Type.Var? rhs)
		   (member lhs rest)
		   (member rhs (member lhs rest)))
	      (sub rhs lhs (remove lhs rest))]

	     ;; Rule 16
	     [(and (Type.Int? lhs)
		   (Type.EVar? rhs)
		   (member rhs rest))
	      (sub lhs rhs (remove rhs rest))]

	     ;; Rule 17
	     [(and (Type.EVar? lhs)
		   (Type.Int? rhs)
		   (member lhs rest))
	      (sub rhs lhs (remove lhs rest))]

	     [else
	      wl]))]

	 [(Judgement.Check? top)
	  (let ([expr (Judgement.Check.getExpr top)]
		[type (Judgement.Check.getType top)])
	    (cond
	     ;; Rule 18
	     [(and (not (Expr.Lam? expr))
		   (not (Type.Forall? type)))
	      (let ([var (Type.Var.fresh "a")])
		`(,(Judgement.Infer expr
				    var
				    (Judgement.Sub var type))
		  .
		  ,rest))]

	     ;; Rule 19
	     [(Type.Forall? type)
	      `(,(Judgement.Check expr (Type.Forall.getType type))
		,(Type.Forall.getVar type)
		.
		rest)]

	     ;; Rule 20
	     [(and (Expr.Lam? expr)
		   (Type.Arr? type))
	      `(,(Judgement.Check (Expr.Lam.getBody expr) (Type.Arr.getRhs type))
		,(Judgement.Bind (Expr.Lam.getParam expr) (Type.Arr.getLhs type))
		.
		,rest)]

	     ;; Rule 21
	     [(and (Expr.Lam? expr)
		   (Type.EVar? type))
	      (let* ([v1 (Type.EVar.fresh "a1")]
		     [v2 (Type.EVar.fresh "a2")]
		     [f (Type.Arr v1 v2)])
		(sub f
		     type
		     `(,(Judgement.Check (Expr.Lam.getBody expr) v2)
		       ,(Judgement.Bind (Expr.Lam.getParam expr) v1)
		       ,v2
		       ,v1
		       .
		       ,(remove type rest))))]

	     [else
	      wl]))]

	 [(Judgement.Infer? top)
	  (let ([expr (Judgement.Infer.getExpr top)]
		[var (Judgement.Infer.getVar top)]
		[then (Judgement.Infer.getThen top)])
	    (cond
	     ;; Rule 22
	     [(Expr.Var? expr)
	      (let ([lookup (Worklist.lookupBinding expr wl)])
		(if (not lookup)
		    wl
		    `(,(sub lookup var then)
		      .
		      ,rest)))]

	     ;; Rule 23
	     [(Expr.Ann? expr)
	      `(,(Judgement.Check (Expr.Ann.getExpr expr) (Expr.Ann.getType expr))
		,(sub (Expr.Ann.getType expr) var then)
		.
		rest)]

	     ;; Rule 24
	     [(Expr.Int? expr)
	      `(,(sub Type.Int var then)
		.
		,rest)]

	     ;; Rule 25
	     [(Expr.Lam? expr)
	      (let* ([v1 (Type.EVar.fresh "a")]
		     [v2 (Type.EVar.fresh "b")]
		     [f (Type.Arr v1 v2)])
		`(,(Judgement.Check (Expr.Lam.getBody expr) v2)
		  ,(Judgement.Bind (Expr.Lam.getParam expr) v1)
		  ,(sub f var then)
		  ,v2
		  ,v1
		  .
		  ,rest))]

	     ;; Rule 26
	     [(Expr.App? expr)
	      (let ([var2 (Type.Var.fresh "b")])
		`(,(Judgement.Infer (Expr.App.getFunc expr)
				    var2
				    (Judgement.App var2
						   (Expr.App.getArg expr)
						   var
						   then))
		  .
		  ,rest))]


	     [else
	      wl]))]

	 [(Judgement.App? top)
	  (let ([type (Judgement.App.getType top)]
		[expr (Judgement.App.getExpr top)]
		[var (Judgement.App.getVar top)]
		[then (Judgement.App.getThen top)])
	    (cond
	     ;; Rule 27
	     [(Type.Forall? type)
	      (let ([v (Type.EVar.fresh "a")])
		`(,(Judgement.App (sub v (Type.Forall.getVar type) (Type.Forall.getType type))
				  expr
				  var
				  then)
		  ,v
		  .
		  rest))]

	     ;; Rule 28
	     [(Type.Arr? type)
	      `(,(Judgement.Check expr (Type.Arr.getLhs type))
		,(sub (Type.Arr.getRhs type) var then)
		.
		,rest)]

	     ;; Rule 29
	     [(and (Type.EVar? type)
		   (member type rest))
	      (let* ([v1 (Type.EVar.fresh "a1")]
		     [v2 (Type.EVar.fresh "a2")]
		     [f (Type.Arr v1 v2)])
		(sub f
		     type
		     `(,(Judgement.App f expr var then)
		       ,v2
		       ,v1
		       .
		       ,(remove type rest))))]

	     [else
	      wl]))]

	 ;; Non-progress
	 [else
	  wl]))))

(define (Worklist.reduceN wl n)
  (print wl)
  (if (= n 0)
      wl
      (Worklist.reduceN (Worklist.reduce wl)
			(1- n))))

(define (Worklist.reduceMany wl)
  (let loop ([prev '()]
	     [cur wl]
	     [limit 9999])
    (print cur)
    (if (or (<= limit 0)
	    (equal? prev cur))
	cur
	(loop cur
	      (Worklist.reduce cur)
	      (1- limit)))))


;;; Examples

(define Expr.Example.identity
  (Expr.Lam (Expr.Var "x")
	    (Expr.Var "x")))

(define Expr.Example.addOne
  (Expr.Lam (Expr.Var "x")
	    (Expr.App (Expr.App (Expr.Var "add")
				(Expr.Var "x"))
		      (Expr.Int 1))))

(define Expr.Example.compose
  (Expr.Lam (Expr.Var "f")
	    (Expr.Lam (Expr.Var "g")
		      (Expr.Lam (Expr.Var "x")
				(Expr.App (Expr.Var "f")
					  (Expr.App (Expr.Var "g")
						    (Expr.Var "x")))))))

(define Worklist.Example.checkIdentity
  (list (Judgement.Check Expr.Example.identity
			 (Type.Arr Type.Int Type.Int))))

(define Worklist.Example.inferAddOne
  (list (Judgement.Infer Expr.Example.addOne
			 (Type.Var "t")
			 (Judgement.Bind Expr.Example.addOne
					 (Type.Var "t")))
	(Judgement.Bind (Expr.Var "add")
			(Type.Arr Type.Int
				  (Type.Arr Type.Int
					    Type.Int)))))

(define Worklist.Example.inferCompose
  (list (Judgement.Infer Expr.Example.compose
			 (Type.Var "t")
			 (Judgement.Bind Expr.Example.compose
					 (Type.Var "t")))))

(define Worklist.Example.1
  (list (Judgement.Sub (Type.Arr (Type.Arr Type.Int Type.Int)
				 Type.Int)
		       (Type.Arr (Type.Forall (Type.Var "a")
					      (Type.Arr Type.Int Type.Int))
				 Type.Int))))
(define Worklist.Example.2
  (list (Judgement.Check (Expr.App Expr.Example.identity
				   (Expr.Int 67))
			 Type.Int)))
