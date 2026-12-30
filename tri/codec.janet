(def- uuid-pattern
  (peg/compile '{:main (* (8 :h) "-" (4 :h) "-7" (3 :h) "-" (set "89ab") (3 :h) "-" (12 :h) -1)
                 :h (set "0123456789abcdef")}))

(defn uuid? [s]
  (and (string? s) (= 36 (length s)) (not (nil? (peg/match uuid-pattern s)))))

(defn uuid-bytes [ms]
  (def b (os/cryptorand 16))
  (var t ms)
  (for i 0 6
    (put b (- 5 i) (mod t 256))
    (set t (math/floor (/ t 256))))
  (put b 6 (bor 0x70 (band 0x0f (b 6))))
  (put b 8 (bor 0x80 (band 0x3f (b 8))))
  b)

(def- hex (seq [i :range [0 256]] (string/format "%02x" i)))

(defn uuid [b]
  (assert (= 16 (length b)) "invalid UUID size")
  (string (hex (b 0)) (hex (b 1)) (hex (b 2)) (hex (b 3)) "-"
          (hex (b 4)) (hex (b 5)) "-" (hex (b 6)) (hex (b 7)) "-"
          (hex (b 8)) (hex (b 9)) "-" (hex (b 10)) (hex (b 11))
          (hex (b 12)) (hex (b 13)) (hex (b 14)) (hex (b 15))))

# Canonical keys keep indexed lookups independent of dictionary insertion order.
(defn- jdn [x]
  (case (type x)
    :struct
    (do
      (assert (nil? (struct/getproto x)) "struct prototypes cannot be stored")
      (string "{" (string/join (sort (seq [[k v] :pairs x] (string (jdn k) " " (jdn v)))) " ") "}"))
    :tuple
    (let [items (string/join (map jdn x) " ")]
      (if (= :brackets (tuple/type x)) (string "[" items "]") (string "(" items ")")))
    (do
      (assert (or (and (number? x) (< math/-inf x math/inf))
                  (boolean? x) (string? x) (keyword? x) (symbol? x) (nil? x))
              "expected an immutable Janet value")
      (def s (if (= 0 x) "0" (string/format "%j" x)))
      (when (symbol? x) (assert (= x (parse s)) "invalid symbol"))
      s)))

(defn encode [x]
  (assert (not (nil? x)) "nil is not a fact")
  # SQLite TEXT holds canonical JDN. Tag both kinds of BLOB, including empty strings.
  (cond
    (uuid? x)
    (let [s (string/replace-all "-" "" x)
          b (buffer "\x01")]
      (loop [i :range [0 32 2]]
        (buffer/push-byte b (scan-number (string/slice s i (+ i 2)) 16)))
      b)
    (string? x) (buffer "\x00" x)
    (jdn x)))

(defn decode [v]
  (if (buffer? v)
    (case (get v 0)
      0 (string/slice v 1)
      1 (uuid (string/slice v 1))
      (error "invalid fact encoding"))
    (parse v)))
