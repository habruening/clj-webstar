(ns webstar.quasiquote)

(defmacro qq 
  "Quasiquote. It behaves like syntax quote with unquote and unquote-splicing. But it does not automatically
   bring symbols into namespaces. This is required when working with DSLs, because normally you don't want your
   expressions in a DSL namespaced."
  [code]
  (cond

    (symbol? code)
    (list 'quote code)

    (number? code)
    code

    (string? code)
    code

    (keyword? code)
    code

    (vector? code)
    (apply vector (map #(list `qq %) code))

    (map? code)
    (update-keys (update-vals code #(list `qq %)) #(list `qq %))

    (and (= (type code) clojure.lang.Cons)
         (= (first code) 'clojure.core/unquote))
    (second code)

    (and (= (type code) clojure.lang.Cons)
         (= (first code) 'quote))
    (list 'quote  code)

    (list? code)
    `(concat ~@(map (fn [part]
                      (if (and (= (type part) clojure.lang.Cons)
                               (= (first part) 'clojure.core/unquote-splicing))
                        (second part)
                        [`(qq ~part)]))
                    code))))


(comment
  (qq 4)
  (qq b)
  (qq bd#)
  (qq "abc")
  (qq ())
  (qq [])
  (qq (a))
  (qq (a b))
  (qq ({a b}))
  (qq {a b})
  (qq [a b c])
  (qq (a [b c d] e))
  (qq (a (b c d) e))
  (qq (a ($ (+ 1 1)) b))
  (qq (dd `abc))
  (let [x 'b] (qq 4))
  (let [x 'b] (qq (~x)))
  (let [x 'b] (qq (a (~x))))
  (let [x 'b] (qq ({a (~x)})))
  (let [x 'b] (qq {a (~x)}))
  (let [x 'b] (qq [a (~x) c]))
  (let [x 'b] (qq (a [(~x) c d] e)))
  (let [x 'b] (qq (a ((~x) c d) e)))
  (let [x 'b] (qq ({a (~x) c d} e)))
  (let [x 'b] (qq (~(map identity ['a (qq ((~x) c))]))))
  (let [b 3]
    (qq ~b))
  (let [b 3]
    (qq (a b ~b c ~(+ 1 b))))
  (let [b '(x y)]
    (qq (a b ~b c)))
  (let [b '(x y)]
    (qq (a b ~@b c)))
  (let [x 'b] (qq (f ~x)))
  (qq 'a)
  (let [x '(b c)] (qq (a d ~@x)))


  ; As we can see, qq accepts unquote and unquote splicing. That is the purpose of it. For the user
  ; this confusing. It looks like a normal function or macro but behaves like syntax quote.
  ; Most developers believe, that unquote can only existing in syntax quote.
  ; The recommended way is to use qq in other macros in a way that a quote symbol is expected.
  ; But that is your decision how to use `qq`. It works well how it is.

  ; Let's see a few examples how `qq` can be used.

  (defmacro does-not-work [code]
    (qq ~code))
  ; This does not work, because unquote would not be recognised. The macro qq would not go into code.
  ; (qq ~code) is just expanded to code. But that is not what we want. We want the expansion to go into
  ; whatever code is. But once writing down (qq ~code) the expansion already happens. So it does not work
  ; like this.
  (let [x 3]
    (does-not-work '(adsf ~x)))
  (macroexpand-1 '(does-not-work '(adsf ~x)))

  (defmacro this-works [code]
    `(qq ~code))
  ; This is how it works. The qq expansion must happen in the moment, when qq is called. This can
  ; be achieved by not directly expanding, but by injecting the qq macro call instead, so that qq
  ; is expanded in place with the full code the full expression.
  (let [a 'x]
    (this-works (+ ~a 2)))
  ; However, as said above, for the user this is not very intuitive. He is not aware, that we have
  ; something like quoting. So we should force him to use the quote symbol.

  (defmacro the-right-way [code]
    (assert (and (list code) (= (first code) 'quote)))
    `(qq ~(second code)))
  (the-right-way '(+ a 2))
  (let [x 3]
    (the-right-way '(adsf ~x)))

  ; Nested runtime expressions only work with explicit calls to qq. In practice we would
  ; rename qq in our namespace. For example to something like query or js. 
  (let [a 3
        x (qq (u v ~a))]
    (the-right-way '(adsf ~x)))

  ; Often the qq call can be implemented and expressions can be composed at runtime in an
  ; intuitive way. We can use the same name.
  (defmacro clojure-synta-for-python [code]
    (assert (and (list code) (= (first code) 'quote)))
    `(qq ~(second code)))
  (let [x-initial-value 16
        a-initial 'rect.size]
    (clojure-synta-for-python
     '((x = ~x-initial-value)
       (y = ~{"a" (clojure-synta-for-python '(inc ~a-initial)) "x" x-initial-value}))))
  )