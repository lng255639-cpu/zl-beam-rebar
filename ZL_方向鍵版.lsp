;;; =====================================================================
;;;  ZL_方向鍵版.lsp  --  折梁(山形斜梁) / 平梁 / 連續梁 縱向配筋圖 自動繪製
;;;
;;;  載入: APPLOAD 或 (load "ZL.lsp")
;;;  方向鍵版: 輸入表格為 Windows 視窗, 方向鍵 / Enter 移動輸入格;
;;;          電腦無法執行 PowerShell 時自動改用 AutoCAD 表格
;;;  指令: ZL  -> 跳出輸入表格, 填完按 [確定] 再點插入位置
;;;
;;;  表格內容:
;;;    梁種類: 地梁 / 大梁 / 小梁 (決定鋼筋伸展長度, 依「鋼筋配置」標準圖)
;;;    每跨一欄, 由左往右; 超過 4 跨時左右捲動
;;;      TO 上層第一層筋   號數 左 中 右 (根數)
;;;      TI 上層第二層筋   號數 左 中 右
;;;      BO 下層第一層筋   號數 左 中 右
;;;      BI 下層第二層筋   號數 左 中 右
;;;      S  箍筋           號數 左 中 右 (間距 cm)
;;;      M  腰筋           例 2x3-#4 (2 支 x 3 排), 0 = 無
;;;    地梁: 下層一 = 內排, 下層二 = 最外排 (只填下層一時為最外排);
;;;          可填板厚, 腰筋避開板厚: 最下排在板頂上 7.5cm, 其餘往上均佈至上層筋
;;;    梁端: 勾「左端連續 / 右端連續」時, 該端梁往外延續 (畫到折斷線, 伸展長度採連續端)
;;;    表格內方向鍵上下左右移動, Enter 往下; 號數選單直接打數字
;;;    支承: 大梁 = 接柱(頂層) / 接柱(非頂層) / 接梁 ; 地梁 = 接柱 / 接梁 ; 小梁 = 接梁
;;;    主筋號數: 勾選「整根同步」時, 改任一格, 全部跨、全部層一起改
;;;
;;;  伸展長度 (由支承內面起算, 不足 Ld 者取 Ld, 進位至 5cm):
;;;              上層筋 不連續端   上層筋 連續端          下層筋 不連續端/連續端
;;;    大梁      0.3 Ln            0.3 Ln (兩側取大者)    Ln/8 , Ln/5
;;;    小梁      Ln/4              0.3 Ln (兩側取大者)    Ln/8 , Ln/5
;;;    地梁      與大梁上下相反: 上層加強筋在跨中, 距支承 Ln/8 (不連續端) , Ln/5 (連續端);
;;;              下層加強筋在支承, 伸入 0.3 Ln (連續端取兩側大者)
;;;
;;;  ※ 折梁: 以屋脊為中心左右對稱, 第1跨的「左」= 屋脊側, 「右」= 外柱側。
;;;          左支承 = 整根最左端支承, 寬度及型式可與右端不同。
;;;  ※ 平梁 (不勾選折梁): 由左端支承開始往右畫, 兩端為不連續端 (勾選連續者除外)。
;;;  ※ 伸展長度以尺寸標註物件標示 (標註型式 ZL_比例, 字高同鋼筋標示)。
;;;  ※ 尺寸一律以 cm 輸入; 繪圖單位選 mm 時自動放大 10 倍。
;;;
;;;  圖層: rc(混凝土) STEEL(鋼筋) labels(標註) 2(引線) text(梁名) 1-I(交接梁)
;;; =====================================================================
(vl-load-com)

;;; ---------- 可調整常數 (單位 cm) ----------
(setq *zl:cover* 6.0)   ; 梁面至第1排主筋中心
(setq *zl:gap*   3.6)   ; 第1排與第2排主筋中心距
(setq *zl:bendr* 3.0)   ; 柱端主筋彎折半徑
(setq *zl:stirext* 2.0) ; 箍筋突出上下主筋長度
(setq *zl:first* 5.0)   ; 第一支箍筋距支承面
(setq *zl:round* 5.0)   ; 伸展長度進位單位
(setq *zl:wpass* 5.0)   ; 腰筋伸過支承中心線長度
(setq *zl:wslab* 7.5)   ; 地梁有板時, 最下排腰筋距板頂
(setq *zl:colh*  3.2)   ; 上柱線長度 = 字高倍數 (1/50 時 40cm)

;; 伸展長度係數 (kgf/cm2, 混凝土設計規範簡化式, 如採用其他版本請改這裡)
(setq *zl:kd1* 0.15)    ; #6 以下: Ld = 0.15 fy db / sqrt(fc')
(setq *zl:kd2* 0.19)    ; #7 以上: Ld = 0.19 fy db / sqrt(fc')
(setq *zl:ktop* 1.3)    ; 上層筋修正係數
(setq *zl:kdh* 0.075)   ; 彎鉤 Ldh = 0.075 fy db / sqrt(fc')

;; 主筋在表格內的排列順序
(setq *zl:order* '("t1" "t2" "b1" "b2"))

;; 號數 直徑(D) db(cm)
(setq *zl:bars* '((3 10 0.953) (4 13 1.27) (5 16 1.59) (6 19 1.91) (7 22 2.22) (8 25 2.54)
                  (9 29 2.87) (10 32 3.22) (11 36 3.58)))

;;; ---------- 字串/數值 ----------
(defun zl:n2s (v / s)
  (setq s (rtos v 2 2))
  (if (vl-string-search "." s)
    (setq s (vl-string-right-trim "." (vl-string-right-trim "0" s))))
  s)

(defun zl:trim (s) (vl-string-trim " \t" s))

(defun zl:none (s)
  (or (null s)
      (member (strcase (zl:trim s)) '("" "0" "-" "N" "NO" "NONE" "無"))))

;; 字串 -> 實數, 非數字傳回 nil
(defun zl:num (s / v)
  (setq v (distof (zl:trim s) 2))
  (if v (float v)))

(defun zl:put (key val lst)
  (if (assoc key lst)
    (subst (cons key val) (assoc key lst) lst)
    (append lst (list (cons key val)))))

(defun zl:ceil (v / n)
  (setq n (fix v))
  (if (> (- v n) 1e-6) (1+ n) n))
(defun zl:up (v) (* *zl:round* (zl:ceil (/ v *zl:round*))))
(defun zl:dn (v) (* *zl:round* (fix (+ (/ v *zl:round*) 1e-6))))

;; "#7" / "7" / "D22" -> 7 ; 無效傳回 nil
(defun zl:size (s / n r)
  (setq s (strcase (zl:trim s)))
  (cond ((= s "") nil)
        ((= (substr s 1 1) "D")
         (setq n (atoi (substr s 2)))
         (foreach b *zl:bars* (if (= (cadr b) n) (setq r (car b))))
         r)
        (T (setq n (atoi (if (= (substr s 1 1) "#") (substr s 2) s)))
           (if (assoc n *zl:bars*) n))))

(defun zl:db (n) (caddr (assoc n *zl:bars*)))

;; "2x3-#4" (2 支 x 3 排) -> (排數 號數) ; "6-#4" 視為兩面共 6 支 = 3 排 ; 無效傳回 nil
(defun zl:waistp (s / p q n sz)
  (setq s (strcase (zl:trim s)) p (vl-string-search "-" s))
  (if (and p (setq sz (zl:size (substr s (+ p 2)))))
    (progn
      (setq q (vl-string-search "X" s))
      (if (and q (< q p))
        (setq n (if (> (atoi s) 0) (atoi (substr s (+ q 2))) 0))
        (setq n (zl:ceil (/ (atoi s) 2.0))))
      (if (> n 0) (list n sz)))))

;;; ---------- 伸展長度 (cm) ; fc fy ldn 為目前設定 ----------
(defun zl:ld (n top / db)
  (setq db (zl:db n))
  (if (> ldn 0.0)
    (* ldn db)
    (max 30.0 (* (if (<= n 6) *zl:kd1* *zl:kd2*) (/ fy (sqrt fc)) db (if top *zl:ktop* 1.0)))))
(defun zl:ldh (n / db)
  (setq db (zl:db n))
  (max 15.0 (* 8.0 db) (* *zl:kdh* (/ fy (sqrt fc)) db)))


(defun zl:sv (s key) (cdr (assoc key s)))

;;; ---------- 向量 ----------
(defun zl:add (a b) (list (+ (car a) (car b)) (+ (cadr a) (cadr b)) 0.0))
(defun zl:sub (a b) (list (- (car a) (car b)) (- (cadr a) (cadr b)) 0.0))
(defun zl:scl (a s) (list (* (car a) s) (* (cadr a) s) 0.0))
(defun zl:unit (a / l)
  (setq l (sqrt (+ (* (car a) (car a)) (* (cadr a) (cadr a)))))
  (if (> l 1e-12) (list (/ (car a) l) (/ (cadr a) l) 0.0) (list 1.0 0.0 0.0)))
(defun zl:rot (v a)
  (list (- (* (car v) (cos a)) (* (cadr v) (sin a)))
        (+ (* (car v) (sin a)) (* (cadr v) (cos a))) 0.0))

;;; ---------- 表格 ----------
(defun zl:layer (nm col lt)
  (if (not (tblsearch "LAYER" nm))
    (entmake (list '(0 . "LAYER") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLayerTableRecord") (cons 2 nm) '(70 . 0)
                   (cons 62 col) (cons 6 lt)))))

(defun zl:style (nm font)
  (if (not (tblsearch "STYLE" nm))
    (entmake (list '(0 . "STYLE") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbTextStyleTableRecord") (cons 2 nm) '(70 . 0)
                   '(40 . 0.0) '(41 . 0.8) '(50 . 0.0) '(71 . 0) '(42 . 2.5)
                   (cons 3 font) '(4 . ""))))
  nm)

;;; ---------- 圖元 ----------
(defun zl:line (p1 p2 lay col)
  (entmake (list '(0 . "LINE") (cons 8 lay) (cons 62 col) (cons 10 p1) (cons 11 p2))))

;; pts: ((pt . bulge) ...)
(defun zl:pl (pts lay col cls extra / el)
  (setq el (append (list '(0 . "LWPOLYLINE") '(100 . "AcDbEntity") (cons 8 lay) (cons 62 col))
                   extra
                   (list '(100 . "AcDbPolyline") (cons 90 (length pts)) (cons 70 (if cls 1 0)))))
  (foreach x pts
    (setq el (append el (list (list 10 (car (car x)) (cadr (car x))) (cons 42 (cdr x))))))
  (entmake el))

(defun zl:txt (pt hh rot str lay col sty jus / j72 j73)
  (setq j72 0 j73 0)
  (cond ((= jus "ML") (setq j72 0 j73 2))
        ((= jus "C")  (setq j72 1 j73 0))
        ((= jus "MC") (setq j72 1 j73 2)))
  (entmake (list '(0 . "TEXT") (cons 8 lay) (cons 62 col) (cons 10 pt) (cons 40 hh)
                 (cons 1 str) (cons 50 rot) (cons 41 0.8) (cons 7 sty)
                 (cons 72 j72) (cons 11 pt) (cons 73 j73))))

;; 實心箭頭: tip=箭尖, dir=指向箭尖方向
(defun zl:arrow (tip dir la aw lay col / bc pp)
  (setq dir (zl:unit dir)
        bc  (zl:sub tip (zl:scl dir la))
        pp  (list (- (cadr dir)) (car dir) 0.0))
  (entmake (list '(0 . "SOLID") (cons 8 lay) (cons 62 col) (cons 10 tip)
                 (cons 11 (zl:add bc (zl:scl pp (/ aw 2.0))))
                 (cons 12 (zl:sub bc (zl:scl pp (/ aw 2.0))))
                 (cons 13 (zl:sub bc (zl:scl pp (/ aw 2.0)))))))

;; 開口箭頭: back=箭尖往尾端方向
(defun zl:oarrow (tip back la lay col / d)
  (setq d (zl:unit back))
  (zl:line tip (zl:add tip (zl:scl (zl:rot d (/ pi 12.0)) la)) lay col)
  (zl:line tip (zl:add tip (zl:scl (zl:rot d (/ pi -12.0)) la)) lay col))

;; lst: ((pt . 半徑) ...) 內部頂點依半徑倒圓角，回傳 ((pt . bulge) ...)
(defun zl:fillet (lst / n out i p0 p1 p2 d1 d2 cr dt an tl rr)
  (setq n (length lst) out (list (cons (car (car lst)) 0.0)) i 1)
  (while (< i (1- n))
    (setq p0 (car (nth (1- i) lst)) p1 (car (nth i lst)) p2 (car (nth (1+ i) lst))
          rr (cdr (nth i lst))
          d1 (zl:unit (zl:sub p1 p0)) d2 (zl:unit (zl:sub p2 p1))
          cr (- (* (car d1) (cadr d2)) (* (cadr d1) (car d2)))
          dt (+ (* (car d1) (car d2)) (* (cadr d1) (cadr d2)))
          an (atan cr dt))
    (if (or (null rr) (<= rr 0.0) (< (abs an) 1e-6))
      (setq out (cons (cons p1 0.0) out))
      (setq tl  (* rr (/ (sin (/ (abs an) 2.0)) (cos (/ (abs an) 2.0))))
            out (cons (cons (zl:add p1 (zl:scl d2 tl)) 0.0)
                      (cons (cons (zl:sub p1 (zl:scl d1 tl))
                                  (/ (sin (/ an 4.0)) (cos (/ an 4.0))))
                            out))))
    (setq i (1+ i)))
  (reverse (cons (cons (car (last lst)) 0.0) out)))

;;; ---------- 幾何 ----------
;;; 局部座標: 原點 = 屋脊梁頂 (折梁) 或 左柱外側梁頂 (平梁)，x 往外 (右) 為正，
;;; 梁頂齊平: y = -x*tan。sd=-1 時左右鏡射。
(defun zl:ytop (x) (- (* x tn)))
(defun zl:yd (x d) (- (- (* x tn)) (/ d cs)))      ; 深度 d 之平行線

;; 軸向座標 ta (= 梁中心線上 x / cos)、深度 d、梁深 hh 之點
(defun zl:P (ta d hh / dd)
  (setq dd (- d (/ hh 2.0)))
  (list (- (* ta cs) (* dd sn))
        (- (- (/ hh 2.0 cs)) (* ta sn) (* dd cs))))

;; 局部 -> 世界
(defun zl:W (p)
  (list (+ (car base) (* k sd (car p))) (+ (cadr base) (* k (cadr p))) 0.0))

(defun zl:bar (lst)
  (zl:pl (zl:fillet (mapcar '(lambda (x) (cons (zl:W (car x)) (* k (cdr x)))) lst))
         "STEEL" 1 nil nil))

;; 柱折斷線 (世界座標)
(defun zl:brk (pa pb / x1 x2 y xm ee)
  (setq x1 (min (car pa) (car pb)) x2 (max (car pa) (car pb))
        y (cadr pa) xm (/ (+ x1 x2) 2.0)
        ee (min (* eb k) (* 0.35 (- x2 x1))))
  (zl:pl (mapcar '(lambda (p) (cons p 0.0))
                 (list (list (- x1 ee) y) (list (- xm ee) y) (list (- xm ee) (- y ee))
                       (list (+ xm ee) (+ y ee)) (list (+ xm ee) y) (list (+ x2 ee) y)))
         "rc" 256 nil nil))


;; 虛線線型 (圖內沒有時直接建立, 不依賴 .lin 檔)
(defun zl:ltype (nm)
  (if (not (tblsearch "LTYPE" nm))
    (entmake (list '(0 . "LTYPE") '(100 . "AcDbSymbolTableRecord")
                   '(100 . "AcDbLinetypeTableRecord") (cons 2 nm) '(70 . 0)
                   '(3 . "__ __ __ __ __") '(72 . 65) '(73 . 2) '(40 . 19.05)
                   '(49 . 12.7) '(74 . 0) '(49 . -6.35) '(74 . 0))))
  (if (tblsearch "LTYPE" nm) nm "Continuous"))

(defun zl:warn (s) (if (not (member s warns)) (setq warns (append warns (list s)))))
(defun zl:low (y) (if (or (null lowy) (< y lowy)) (setq lowy y)))

;; 深度 d 的主筋上 x 處, 垂直投影到深度 dd 的點 (局部座標)
(defun zl:Q (x d dd / xx)
  (setq xx (+ x (* (- d dd) sn)))
  (list xx (zl:yd xx dd)))

;;; ---------- 伸展位置 ----------
;;; 主筋資料: (號數 左 中 右) ; en = "L" / "R"
(defun zl:bar4 (i typ) (zl:sv (nth i spans) (nth typ '("t1" "b1" "t2" "b2"))))
(defun zl:topp (typ) (or (= typ 0) (= typ 2)))
(defun zl:has (b) (> (apply 'max (cdr b)) 0))

(defun zl:bdep (s typ / hh)
  (setq hh (zl:sv s "h"))
  (cond ((= typ 0) c) ((= typ 2) (+ c g)) ((= typ 1) (- hh c)) (T (- hh c g))))

;; 腰筋排距 (第 r 排深度 = c + r * 排距, r = 1 ~ 排數):
;;   一般: 上下層筋之間均佈
;;   地梁有板: 最下排在板頂上 *zl:wslab*, 其餘往上均佈至上層筋 (避開板厚)
(defun zl:wgp (s / n)
  (setq n (car (zl:sv s "wst")))
  (if (and (= bt "F") (> slab 0.0))
    (/ (- (zl:sv s "h") slab *zl:wslab* c) n)
    (/ (- (zl:sv s "h") c c) (1+ n))))

;; 是否為整根梁的最外端 (折梁第1跨左側為屋脊, 不算)
(defun zl:outer (i en) (if (= en "L") (and (= i 0) flat) (= i (1- (length spans)))))
;; 最外端是否往外延續 (表格「左端連續 / 右端連續」; 折梁左半用左端)
(defun zl:econt (en) (if (or (= en "L") (= sd -1)) lcon rcon))
;; 該端是否為不連續端
(defun zl:disc (i en) (and (zl:outer i en) (not (zl:econt en))))

;; 標準圖規定之分界距離 (沿梁軸, 由支承內面起算)
(defun zl:raw (i en top / ln la kd fr sp)
  (setq ln (zl:sv (nth i spans) "ls") la ln kd (zl:disc i en))
  (if (and (not kd) (not (zl:outer i en)) (or (= en "R") (> i 0)))
    (setq la (zl:sv (nth (if (= en "L") (1- i) (1+ i)) spans) "ls")))
  ;; sp = 支承加強筋所在之面: 大梁/小梁為上層, 地梁與大梁相反為下層
  (setq sp (if (= bt "F") (not top) top)
        fr (cond (sp (if (and kd (= bt "S")) 0.25 0.3))
                 (kd 0.125)
                 (T 0.2)))
  (/ (* fr (if (and sp (not kd)) (max ln la) ln)) cs))

;; 該面兩層主筋中較大之 Ld
(defun zl:ldf (i top / m b)
  (setq m 0.0)
  (foreach typ (if top '(0 2) '(1 3))
    (setq b (zl:bar4 i typ))
    (if (zl:has b) (setq m (max m (zl:ld (car b) top)))))
  m)

;; 支承加強筋由支承面伸入跨內之長度
(defun zl:cutS (i en top)
  (min (zl:up (max (zl:raw i en top) (zl:ldf i top))) (/ (zl:sv (nth i spans) "ls") cs)))
;; 跨中加強筋起點距支承面 (跨中兩側均須大於 Ld)
(defun zl:cutM (i en top)
  (max 0.0 (zl:dn (min (zl:raw i en top)
                       (- (/ (zl:sv (nth i spans) "ls") cs 2.0) (zl:ldf i top))))))

;; 兩端支承加強筋已相接時, 改為通長
(defun zl:merge (/ i out s b n)
  (setq i 0 out nil)
  (foreach s0 spans
    (setq s s0)
    (foreach typ '(0 1 2 3)
      (setq b (zl:bar4 i typ) n (min (nth 1 b) (nth 3 b)))
      (if (and (> n (nth 2 b))
               (>= (+ (zl:cutS i "L" (zl:topp typ)) (zl:cutS i "R" (zl:topp typ)) 1e-6)
                   (/ (zl:sv s "ls") cs)))
        (progn
          (setq s (zl:put (nth typ '("t1" "b1" "t2" "b2")) (list (car b) (nth 1 b) n (nth 3 b)) s))
          (zl:warn (strcat "第" (itoa (1+ i)) "跨 " (if (zl:topp typ) "上" "下")
                           "層加強筋兩端伸展後已相接, 中央改為 " (itoa n) " 支通長")))))
    (setq out (append out (list s)) i (1+ i)))
  (setq spans out))

;;; ---------- 主筋 ----------
;;; typ: 0=上層第1排 1=下層第1排 2=上層第2排 3=下層第2排
;;;      (柱端垂直段由外而內依此順序，間距 g)

;; 柱內垂直段端點:
;;   地梁: 彎鉤長取 12db 與 h/4 大者
;;   上層筋往下至下層第2排筋上方 rb 處 (不低於柱內面梁底); 下層筋往上至梁頂下 2c
(defun zl:legend (xv cc top ybot ytp hh db / y)
  (cond
    ((= bt "F")
     (setq y (max (* 12.0 db) (/ hh 4.0))
           y (if top (- (cadr cc) y) (+ (cadr cc) y))))
    (top
     (setq y (max ybot (+ (zl:yd xv (- hh c g)) rb)))
     (if (> y (- (cadr cc) (* 2.0 c))) (setq y (- (cadr cc) (* 0.5 hh)))))
    (T
     (setq y (- ytp (* 2.0 c)))
     (if (< y (+ (cadr cc) (* 2.0 c))) (setq y (+ (cadr cc) (* 0.5 hh))))))
  (list xv y))

;; 主筋在區段 z (= 3*跨 + 0左/1中/2右) 的端點; st=T 起點, nil 終點
;; 傳回 ((pt . 半徑) ...) 由左往右
(defun zl:epts (typ z st d / top i zz s hh off x w nb xf sg cc ee xv n lst xc p1 pa bb lim)
  (setq top (zl:topp typ) off (* typ g) i (/ z 3) zz (rem z 3) s (nth i spans)
        hh (zl:sv s "h") sg (if st -1.0 1.0) n (car (zl:bar4 i typ)))
  (cond
    ((= zz 1)                                      ; 跨中加強筋
     (setq x (if st
               (+ (zl:sv s "xs") (* cs (zl:cutM i "L" top)))
               (- (zl:sv s "xe") (* cs (zl:cutM i "R" top))))))
    ((and st (= zz 2)) (setq x (- (zl:sv s "xe") (* cs (zl:cutS i "R" top)))))
    ((and (not st) (= zz 0)) (setq x (+ (zl:sv s "xs") (* cs (zl:cutS i "L" top)))))
    ((and st (= i 0) (not flat))                   ; 屋脊: 交叉延伸
     (if top
       (setq xc  (/ (- g) (* 4.0 sn))
             p1  (list xc (zl:yd xc d))
             pa  (list (- (car p1) (* (/ hh 3.0) cs)) (- (cadr p1) (* (/ hh 3.0) sn)))
             lst (list (cons pa 0.0) (cons p1 0.0)))
       (progn
         (setq bb  (if (= typ 1) (+ c (/ g 2.0)) (- c (/ g 2.0)))
               xc  (/ (- bb d) (* 2.0 sn))
               lim (* 1.5 hh))
         (if (<= (abs xc) lim)
           (setq p1  (list xc (zl:yd xc d))
                 pa  (list (- (car p1) (* 0.45 hh cs)) (- (cadr p1) (* 0.45 hh sn)))
                 lst (list (cons pa 0.0) (cons p1 0.0)))
           (setq lst (list (cons (list (- lim) (zl:yd (- lim) d)) 0.0)))))))
    (T                                             ; 支承端
     (setq nb (if (not (zl:outer i (if st "L" "R"))) (nth (if st (1- i) (1+ i)) spans))
           xf (zl:sv s (if st "xs" "xe"))
           w  (cond ((not st) (zl:sv s "cw")) (nb (zl:sv nb "cw")) (T w0)))
     (cond
       ((and (null nb) (zl:econt (if st "L" "R")))        ; 最外端往外延續: 直通到折斷線
        (setq x (+ xf (* sg (+ w xt)))))
       ((and nb (<= d (+ (- (zl:sv nb "h") c) 1e-6)))     ; 中間支承: 伸入鄰跨 Ld
        (setq x (max (* cs (zl:up (zl:ld n top))) (- w c))
              x (min x (+ w (* 0.95 (zl:sv nb "ls"))))
              exts (if (equal (zl:sv nb "h") hh 1e-6)
                     (cons (list top i xf (+ xf (* sg x)) d (/ x cs) (if st 2 1)) exts)
                     exts)
              x (+ xf (* sg x))))
       ((and (null nb) (= bt "S") (not top))              ; 小梁下層筋直線伸入支承
        (setq x (+ xf (* sg (min (+ (/ w 2.0) 15.0) (- w 5.0))))))
       (T                                                 ; 彎入柱內錨定
        (if (< (- w c) (zl:ldh n))
          (zl:warn (strcat (if (and (= sd -1) (= i (1- (length spans))))
                             "折梁左" (strcat "第" (itoa (1+ i)) "跨" (if st "左" "右")))
                           "端支承寬 " (zl:n2s w)
                           " 扣保護層後小於 #" (itoa n) " 之 Ldh=" (itoa (zl:ceil (zl:ldh n))) "cm")))
        (setq xv (+ xf (* sg (- w c off)))
              cc (list xv (zl:yd xv d))
              ee (zl:legend xv cc top (zl:yd xf hh)
                            (zl:ytop (if st xf (zl:sv s "xo"))) hh (zl:db n))
              lst (if st
                    (list (cons ee 0.0) (cons cc rb))
                    (list (cons cc rb) (cons ee 0.0))))))))
  (if lst lst (list (cons (list x (zl:yd x d)) 0.0))))

;; 一條主筋線 (區段 za ~ zb)
(defun zl:run (typ za zb d)
  (zl:bar (append (zl:epts typ za T d) (zl:epts typ zb nil d))))

;; 截斷記號 (45度短線)
(defun zl:tick (x d top st / q)
  (setq q (* 0.9 g))
  (zl:line (zl:W (list x (zl:yd x d)))
           (zl:W (zl:Q (+ x (* (if st -1.0 1.0) q cs)) d (+ d (* (if top 1.0 -1.0) q)))) "STEEL" 1))
(defun zl:tickz (typ z st d / p)
  (setq p (zl:epts typ z st d))
  (zl:tick (car (car (if st (last p) (car p)))) d (zl:topp typ) st))

;; cnt 中 >= v 的連續區段 ((za zb) ...)
(defun zl:level (cnt v z0 / z a out)
  (setq z z0)
  (foreach n cnt
    (if (>= n v)
      (if (null a) (setq a z))
      (if a (setq out (cons (list a (1- z)) out) a nil)))
    (setq z (1+ z)))
  (if a (setq out (cons (list a (1- z)) out)))
  (reverse out))

;; 某一排主筋: 號數及深度相同的相鄰跨視為同一組, 逐層找出連續區段
(defun zl:bars (typ / i j n0 d b cnt v lv up par)
  (setq i 0 n0 (length spans))
  (while (< i n0)
    (setq b (zl:bar4 i typ))
    (if (not (zl:has b))
      (setq i (1+ i))
      (progn
        (setq j i d (zl:bdep (nth i spans) typ) cnt (cdr b))
        (while (and (< (1+ j) n0)
                    (zl:has (zl:bar4 (1+ j) typ))
                    (= (car (zl:bar4 (1+ j) typ)) (car b))
                    (equal (zl:bdep (nth (1+ j) spans) typ) d 1e-6))
          (setq j (1+ j) cnt (append cnt (cdr (zl:bar4 j typ)))))
        ;; 第 1 支畫線, 其餘僅於截斷處加記號
        (setq up (zl:level cnt 1 (* 3 i)) v 2)
        (foreach r up (zl:run typ (car r) (cadr r) d))
        (while (<= v (apply 'max cnt))
          (setq lv (zl:level cnt v (* 3 i)))
          (foreach r lv
            (if (not (member r up))
              (progn
                (foreach q up
                  (if (and (<= (car q) (car r)) (>= (cadr q) (cadr r))) (setq par q)))
                (if (/= (car r) (car par)) (zl:tickz typ (car r) T d))
                (if (/= (cadr r) (cadr par)) (zl:tickz typ (cadr r) nil d)))))
          (setq up lv v (1+ v)))
        (setq i (1+ j))))))

;;; ---------- 腰筋 ----------
(defun zl:waist (/ i j n0 s e hh gp r d x1 x2)
  (setq i 0 n0 (length spans))
  (while (< i n0)
    (setq s (nth i spans) hh (zl:sv s "h") j i)
    (if (zl:sv s "wst")
      (progn
        (while (and (< (1+ j) n0) (equal (zl:sv (nth (1+ j) spans) "wst") (zl:sv s "wst"))
                    (equal (zl:sv (nth (1+ j) spans) "h") hh 1e-6))
          (setq j (1+ j)))
        ;; 兩端伸過支承中心線即截斷, 不彎折
        (setq e  (nth j spans) gp (zl:wgp s) r 1
              x1 (cond ((> i 0) (- (/ (+ (zl:sv (nth (1- i) spans) "xe") (zl:sv s "xs")) 2.0) *zl:wpass*))
                       ((not flat) 0.0)
                       (lcon (- xt))
                       (T (max c (- (/ w0 2.0) *zl:wpass*))))
              x2 (if (and (= j (1- n0)) (zl:econt "R"))
                   (+ (zl:sv e "xo") xt)
                   (min (- (zl:sv e "xo") c) (+ (/ (+ (zl:sv e "xe") (zl:sv e "xo")) 2.0) *zl:wpass*))))
        (repeat (car (zl:sv s "wst"))
          (setq d (+ c (* r gp)))
          (zl:bar (list (cons (list x1 (zl:yd x1 d)) 0.0) (cons (list x2 (zl:yd x2 d)) 0.0)))
          (setq r (1+ r)))))
    (setq i (1+ j))))

;;; ---------- 標示 ----------
;; 離 t0 最近, 在 lo ~ hi 之間且不落在 obs=((起 迄) ...) 任一區間的位置; 找不到傳回 nil
(defun zl:clear (t0 lo hi obs / r n)
  (setq n 0)
  (while (and (null r) (<= (* n 0.2 hl) (- hi lo)))
    (foreach x (list (+ t0 (* n 0.2 hl)) (- t0 (* n 0.2 hl)))
      (if (and (null r) (>= x lo) (<= x hi)
               (not (vl-some '(lambda (o) (and (> x (car o)) (< x (cadr o)))) obs)))
        (setq r x)))
    (setq n (1+ n)))
  r)

;; 引線. items=((字串 深度 ...) ...) 一個字串可指多排鋼筋, 各排都畫箭頭; 第1排在前, 最後一個深度須離梁面最遠; dirn -1=往上(上層筋) 1=往下(下層筋)
;; dl = 各列文字離梁面距離
(defun zl:lbl (items ta dirn hh dl / face outer tips i p q)
  (if items
    (progn
      (setq face (if (< dirn 0) 0.0 hh)
            outer (zl:P ta (+ face (* dirn (car dl))) hh)
            tips (apply 'append
                        (mapcar '(lambda (x) (mapcar '(lambda (d) (zl:W (zl:P ta d hh))) (cdr x))) items)))
      (if (> dirn 0) (zl:low (- (cadr outer) hl)))
      (setq outer (zl:W outer))
      (zl:line (last tips) outer "2" 7)
      (foreach p tips (zl:oarrow p (zl:sub outer p) (* 0.33 hl k) "2" 7))
      (setq i 0)
      (foreach x items
        (setq p (zl:W (zl:P ta (+ face (* dirn (nth i dl))) hh))
              q (zl:add p (zl:scl rdir (* 0.8 hl k))))
        (zl:line p q "2" 7)
        (zl:txt (zl:add q (zl:scl rdir (* 0.1 hl k))) (* hl k) rot (car x) "labels" 2 "romans" "ML")
        (setq i (1+ i))))))

;; 某一面的主筋標示: 左中右根數相同只標中央, 不同則三處分別標
(defun zl:barlab (idx top ta1 ta2 tam / s hh lay it pos lay2)
  (setq s (nth idx spans) hh (zl:sv s "h") lay (if top '(0 2) '(1 3)))
  (foreach j (if (vl-every '(lambda (y / b) (setq b (zl:bar4 idx y))
                              (= (nth 1 b) (nth 2 b) (nth 3 b))) lay)
               '(2) '(1 2 3))
    (setq it nil pos (nth (1- j) (list ta1 tam ta2)))
    (foreach y lay
      (if (> (nth j (zl:bar4 idx y)) 0)
        (setq it (append it (list (list (strcat (itoa (nth j (zl:bar4 idx y))) "-#"
                                                (itoa (car (zl:bar4 idx y))))
                                        (zl:bdep s y)))))))
    (if (and it (not top))                         ; 記錄下層筋標示範圍, 供腰筋引線避讓
      (setq lay2 (* sd hl (+ 1.1 (* 0.75 (apply 'max (mapcar '(lambda (x) (strlen (car x))) it)))))
            obs  (cons (list (min (- pos (* 0.4 hl sd)) (+ pos lay2)) (max (- pos (* 0.4 hl sd)) (+ pos lay2))) obs)))
    (zl:lbl it pos (if top -1 1) hh
            (if (= (length it) 2) (list (* 2.4 hl) (* 1.0 hl)) (list (* 1.4 hl))))))

;; 尺寸標註型式: 依比例及單位各一個, 字高同鋼筋標示, 數字以 cm 顯示
(defun zl:dimsty (/ nm h)
  (setq nm (strcat "ZL_" (zl:n2s sc) (if (= k 10.0) "MM" "")) h (* hl k))
  (if (not (tblsearch "DIMSTYLE" nm))
    (entmake (list '(0 . "DIMSTYLE") '(100 . "AcDbSymbolTableRecord") '(100 . "AcDbDimStyleTableRecord")
                   (cons 2 nm) '(70 . 0) '(3 . "") '(40 . 1.0)
                   (cons 41 (* 0.16 sc k)) '(42 . 0.0) (cons 43 (* 1.5 h)) (cons 44 (* 0.2 h)) '(46 . 0.0)
                   (cons 140 h) (cons 147 (* 0.15 h)) (cons 144 (/ 1.0 k))
                   '(73 . 0) '(74 . 0) '(75 . 0) '(76 . 0) '(77 . 1) '(78 . 8)
                   '(172 . 1) '(174 . 1) '(176 . 256) '(177 . 256) '(178 . 2)
                   '(271 . 1) '(277 . 2) '(278 . 46) '(279 . 0) '(280 . 0) '(289 . 3)
                   (cons 340 (tblobjname "STYLE" "romans")))))
  (if (tblsearch "DIMSTYLE" nm) nm))

;; 尺寸線: 主筋(深度 d) 上 x1~x2, 標於深度 dd (整體標註物件; 延伸線只畫靠近尺寸線的一段)
(defun zl:dimln (x1 x2 d dd str / p1 p2 u off)
  (setq p1 (zl:Q x1 d dd) p2 (zl:Q x2 d dd) u (zl:scl updir (* 0.4 hl k))
        off (if (< dd d) (* 0.7 hl) (* -0.7 hl)))
  (zl:low (- (min (cadr p1) (cadr p2)) (* 0.5 hl)))
  (if (and dsty
           (entmake (list '(0 . "DIMENSION") '(100 . "AcDbEntity") '(8 . "labels") '(100 . "AcDbDimension")
                          (cons 10 (zl:W p2)) (cons 11 (zl:scl (zl:add (zl:W p1) (zl:W p2)) 0.5))
                          '(70 . 33) '(1 . "") (cons 3 dsty)
                          '(100 . "AcDbAlignedDimension")
                          (cons 13 (zl:W (zl:Q x1 d (+ dd off)))) (cons 14 (zl:W (zl:Q x2 d (+ dd off)))))))
    nil
    (zl:dimold (zl:W p1) (zl:W p2) u str)))

;; 標註型式建立失敗時, 以線、箭頭、文字畫
(defun zl:dimold (p1 p2 u str)
  (zl:line p1 p2 "labels" 256)
  (foreach p (list p1 p2) (zl:line (zl:add p u) (zl:sub p u) "labels" 256))
  (zl:arrow p1 (zl:sub p1 p2) (* 0.16 sc k) (* 0.06 sc k) "labels" 4)
  (zl:arrow p2 (zl:sub p2 p1) (* 0.16 sc k) (* 0.06 sc k) "labels" 4)
  (zl:txt (zl:add (zl:scl (zl:add p1 p2) 0.5) (zl:scl updir (* 0.3 hl k)))
          (* hl k) rot str "labels" 2 "romans" "C"))

;; 尺寸列深度 (row = 0,1,2): 移到支承線 (含折斷線) 之外, 平梁各跨同一列
(defun zl:drow (i top row / s dd y)
  (setq s  (nth i spans)
        dd (if top (* -4.0 hl) (+ (zl:sv s "h") (* hl (if (zl:sv s "wst") 6.0 4.6)))))
  (foreach p sups
    (if (or flat (= (car p) i) (= (car p) (1- i)))
      (progn
        (setq y (if top
                  (if (nth 4 p) (+ (nth 4 p) (* 0.6 hl)))
                  (- (nth 3 p) (* 1.5 hl))))
        (if y
          (foreach x (list (nth 1 p) (nth 2 p))
            (setq x  (- (+ (* x sn) (* y cs)))
                  dd (if top (min dd x) (max dd x))))))))
  (+ dd (* (if top -1.5 1.5) row hl)))

;; 伸展長度標註
(defun zl:dims (/ i s b v top row)
  (setq i 0)
  (foreach s spans
    (foreach top '(T nil)
      (foreach en '("L" "R")
        (setq v nil)
        (foreach typ (if top '(0 2) '(1 3))
          (setq b (zl:bar4 i typ) row (nth (if (= en "L") 1 3) b))
          (cond ((> row (nth 2 b)) (setq v (cons (zl:cutS i en top) v)))
                ((and (< row (nth 2 b)) (> (zl:cutM i en top) 0.0))
                 (setq v (cons (zl:cutM i en top) v)))))
        (if (and (cadr v) (equal (car v) (cadr v) 1e-6)) (setq v (list (car v))))
        (setq row 0)
        (foreach x v
          (if (= en "L")
            (zl:dimln (zl:sv s "xs") (+ (zl:sv s "xs") (* x cs)) (zl:bdep s (if top 0 1))
                      (zl:drow i top row) (zl:n2s x))
            (zl:dimln (- (zl:sv s "xe") (* x cs)) (zl:sv s "xe") (zl:bdep s (if top 0 1))
                      (zl:drow i top row) (zl:n2s x)))
          (setq row (1+ row)))))
    (setq i (1+ i)))
  ;; 伸入鄰跨的長度, 兩排同位置只標一次
  (setq v nil)
  (foreach r (reverse exts)
    (setq b (list (car r) (fix (nth 2 r)) (fix (nth 3 r))))
    (if (not (member b v))
      (progn
        (setq v (cons b v))
        (zl:dimln (min (nth 2 r) (nth 3 r)) (max (nth 2 r) (nth 3 r)) (nth 4 r)
                  (zl:drow (cadr r) (car r) (nth 6 r)) (zl:n2s (nth 5 r)))))))

;; 一跨的箍筋範圍、根數及主筋標示
(defun zl:spanlab (s idx / hh st sz sl sm sr tsm ts tf te zn tl tr nl nm nr segs apex dln stp
                           wd tlt ln eff tg gap nw th1 obs txo ta lo hi it)
  (setq hh (zl:sv s "h") st (zl:sv s "stp") sz (strcat "-#" (itoa (car st)) "@")
        sl (nth 1 st) sm (nth 2 st) sr (nth 3 st) ln (/ (zl:sv s "ls") cs) eff (- hh c)
        apex (and (= idx 0) (not flat))
        tsm  (if apex (* (/ hh 2.0) tn) (/ (zl:sv s "xs") cs))         ; 可用範圍起點
        ts   (if apex (+ tsm (* 2.0 sl)) (+ tsm *zl:first*))           ; 第一支箍筋
        tf   (/ (zl:sv s "xe") cs)                                     ; 柱面
        te   (- tf *zl:first*)                                         ; 最後一支箍筋
        zn   (if (= bt "B") (* 2.0 hh) (/ ln 4.0)))                    ; 兩端箍筋範圍
  ;; 標準圖間距限制
  (if (/= bt "F")
    (progn
      (if (and (= bt "B") (> (max sl sr) (/ eff 4.0)))
        (zl:warn (strcat "第" (itoa (1+ idx)) "跨 端部箍筋間距大於 d/4=" (zl:n2s (/ eff 4.0)) "cm")))
      (if (> (max sl sm sr) (/ eff 2.0))
        (zl:warn (strcat "第" (itoa (1+ idx)) "跨 箍筋間距大於 d/2=" (zl:n2s (/ eff 2.0)) "cm")))))
  (if (= bt "B")
    (progn
      (if (and (> hh 90.0) (null (zl:sv s "wst")))
        (zl:warn (strcat "第" (itoa (1+ idx)) "跨 梁深大於 90cm 須加腰筋")))
      (if (and (> hh 90.0) (zl:sv s "wst")
               (> (zl:wgp s) (min 30.0 (/ eff 6.0))))
        (zl:warn (strcat "第" (itoa (1+ idx)) "跨 腰筋間距大於 d/6 或 30cm")))))
  (if (> te ts)
    (progn
      (if (not (= sl sm sr))
        (progn
          (setq nl (zl:ceil (/ (max 0.0 (- zn (- ts tsm))) sl)) tl (+ ts (* nl sl))
                nr (zl:ceil (/ (- zn *zl:first*) sr)) tr (- te (* nr sr)))
          (if (< tl (- tr 1.0))
            (setq nm (1- (zl:ceil (/ (- tr tl) sm)))
                  segs (list (list ts tl (1+ nl) sl) (list tl tr nm sm) (list tr te (1+ nr) sr)))
            (progn
              (if (/= sm (min sl sr))
                (zl:warn (strcat "第" (itoa (1+ idx)) "跨 兩端箍筋範圍已達全跨, 全跨採 @" (zl:n2s (min sl sr)))))
              (setq sl (min sl sr))))))
      (if (null segs) (setq segs (list (list ts te (1+ (zl:ceil (/ (- te ts) sl))) sl))))
      ;; 箍筋尺寸線 (有腰筋時, 線及文字置於中央兩排腰筋之間)
      (setq dln (/ hh 2.0) tg 0.4)
      (if (zl:sv s "wst")
        (setq wd  (zl:wgp s)
              gap (max 1.5 (/ (- wd (* 1.4 hl)) 2.0))
              dln (- (+ c (* wd (/ (+ (car (zl:sv s "wst")) 3) 2))) gap)    ; 中央兩排之下排上方
              tg  (if (< wd (* 1.6 hl)) 0.12 0.4)))
      (setq obs (list (list (- ts (* 0.3 hl)) (+ ts (* 0.3 hl)))))
      (foreach ta (cons ts (mapcar 'cadr segs))
        (zl:line (zl:W (zl:P ta (- c *zl:stirext*) hh))
                 (zl:W (zl:P ta (+ (- hh c) *zl:stirext*) hh)) "STEEL" 256))
      (foreach r segs
        (setq nl (zl:W (zl:P (car r) dln hh)) nr (zl:W (zl:P (cadr r) dln hh))
              stp (strcat (itoa (nth 2 r)) sz (zl:n2s (nth 3 r)))
              wd (* 0.75 hl (strlen stp)))
        (setq obs (cons (list (- (cadr r) (* 0.3 hl)) (+ (cadr r) (* 0.3 hl))) obs))
        (if (> (nth 2 r) 0)
          (progn
            (zl:line nl nr "labels" 256)
            (zl:arrow nl (zl:sub nl nr) (* 0.28 sc k) (* 0.09 sc k) "labels" 4)
            (zl:arrow nr (zl:sub nr nl) (* 0.28 sc k) (* 0.09 sc k) "labels" 4)
            ;; 範圍太窄時文字改放線下, 避免與兩側重疊
            (setq nw (and (cdr segs) (equal r (cadr segs)) (< (- (cadr r) (car r)) wd))
                  th1 (if (and nw gap) 0.8 1.0)       ; 有腰筋時縮小, 放在腰筋與下層筋之間
                  ta  (/ (+ (car r) (cadr r)) 2.0)
                  txo (cons (list (- ta (* 0.5 wd th1) (* 0.3 hl)) (+ ta (* 0.5 wd th1) (* 0.3 hl))) txo))
            (zl:txt (zl:add (zl:scl (zl:add nl nr) 0.5)
                            (zl:scl updir (* k (cond ((not nw) (* tg hl))
                                                     (gap (- (+ gap (* 0.92 hl))))
                                                     (T (* -1.4 hl))))))
                    (* th1 hl k) rot stp "labels" 2 "romans" "C"))))))
  ;; 主筋引線
  (setq tlt (if (> te ts) (+ (/ (+ ts te) 2.0) (* 0.35 hl)) (/ (+ tsm tf) 2.0)))
  (foreach top '(T nil)
    (zl:barlab idx top (+ tsm (* 0.08 ln)) (- tf (* 0.08 ln) (* 3.6 hl)) tlt))
  ;; 腰筋引線: 每排一個箭頭, 只標一次; 避開箍筋文字、箍筋線及下層筋標示
  (if (zl:sv s "wst")
    (progn
      (setq nl (car (zl:sv s "wst")) wd (zl:wgp s) nr 0 it nil
            ta (+ tsm (* 0.3 (- tf tsm)))
            ln (* hl (+ 1.1 (* 0.75 (strlen (zl:sv s "m")))))          ; 引線右側文字長
            lo (+ tsm (if (= sd 1) (* 0.5 hl) ln))
            hi (- tf (if (= sd 1) ln (* 0.5 hl))))
      (repeat nl (setq nr (1+ nr) it (cons (+ c (* nr wd)) it)))       ; 由下往上
      (setq ta (cond ((zl:clear ta lo hi (append txo obs)))
                     ((zl:clear ta (+ tsm (* 0.5 hl)) (- tf (* 0.5 hl)) (append txo obs)))
                     ((zl:clear ta (+ tsm (* 0.5 hl)) (- tf (* 0.5 hl)) txo))
                     (T ta)))
      (zl:lbl (list (cons (zl:sv s "m") it)) ta 1 hh (list (* 3.8 hl)))))
  (if (= sd 1)
    (setq stirn (append stirn (list (cons (zl:sv s "nm")
                                          (if segs (apply '+ (mapcar 'caddr segs)))))))))

;;; ---------- 支承 ----------
;;; id = 支承編號 (-1 = 左端, i = 第 i 跨右側), xa/xb = 左右面
;;; ya/yb = 兩側梁底 (外側無梁時為梁頂), hh = 參考梁深
;;; ty: "T" 接柱-頂層 (柱只往下)  "N" 接柱-非頂層 (柱上下都有; 地梁只往上)  "B" 接梁
(defun zl:support (id xa xb ya yb hh ty / y y2 ee)
  (setq y (min ya yb) ee (min eb (* 0.35 (- xb xa))))
  (if (= ty "N")                                   ; 上柱 (柱線長 = *zl:colh* 倍字高)
    (progn
      (setq y2 (+ (zl:ytop xa) (* *zl:colh* hl)))
      (zl:line (zl:W (list xa (zl:ytop xa))) (zl:W (list xa y2)) "rc" 256)
      (zl:line (zl:W (list xb (zl:ytop xb))) (zl:W (list xb y2)) "rc" 256)
      (zl:brk (zl:W (list xa y2)) (zl:W (list xb y2)))
      (setq y2 (+ y2 ee))))
  (if (and (/= bt "F") (/= ty "B"))
    (progn                                         ; 下柱
      (setq y (- y hh))
      (zl:line (zl:W (list xa ya)) (zl:W (list xa y)) "rc" 256)
      (zl:line (zl:W (list xb yb)) (zl:W (list xb y)) "rc" 256)
      (zl:brk (zl:W (list xa y)) (zl:W (list xb y)))
      (setq y (- y ee)))
    (progn                                         ; 地梁接柱: 梁底連續; 接梁: 支承梁 (示意)
      (if (= ty "B") (setq y (- y (* 0.25 hh))))
      (if (> (- ya y) 1e-6) (zl:line (zl:W (list xa ya)) (zl:W (list xa y)) "rc" 256))
      (zl:line (zl:W (list xa y)) (zl:W (list xb y)) "rc" 256)
      (if (> (- yb y) 1e-6) (zl:line (zl:W (list xb y)) (zl:W (list xb yb)) "rc" 256))))
  (zl:low y)
  (setq sups (cons (list id xa xb y y2) sups)))

;; 梁往外延續的折斷線 (直向, 局部 x 處)
(defun zl:vbrk (x hh / ya yb ym e)
  (setq ya (+ (zl:ytop x) eb) yb (- (zl:yd x hh) eb) ym (/ (+ (zl:ytop x) (zl:yd x hh)) 2.0) e (* 0.67 eb))
  (zl:low yb)
  (zl:pl (mapcar '(lambda (p) (cons (zl:W p) 0.0))
                 (list (list x yb) (list x (- ym e)) (list (- x (* 0.4 eb)) (- ym e))
                       (list (+ x (* 0.4 eb)) (+ ym e)) (list x (+ ym e)) (list x ya)))
         "rc" 256 nil nil))

;; 最外端往外延續: 梁頂、梁底由柱外面 x0 畫到折斷線 x1, 柱外第一支箍筋距柱面 *zl:first*
(defun zl:contend (x0 x1 hh / ta)
  (zl:line (zl:W (list x0 (zl:ytop x0))) (zl:W (list x1 (zl:ytop x1))) "rc" 256)
  (zl:line (zl:W (list x0 (zl:yd x0 hh))) (zl:W (list x1 (zl:yd x1 hh))) "rc" 256)
  (zl:vbrk x1 hh)
  (setq ta (/ (+ x0 (if (> x1 x0) *zl:first* (- *zl:first*))) cs))
  (zl:line (zl:W (zl:P ta (- c *zl:stirext*) hh)) (zl:W (zl:P ta (+ (- hh c) *zl:stirext*) hh)) "STEEL" 256))

;; 地梁板頂線 (虛線, 各跨依其梁深, 連續通過支承)
(defun zl:slabline (/ lt pat lts x0 d)
  (setq lt (zl:ltype "DASHED") x0 0.0)
  (if (and (/= lt "Continuous") (setq pat (cdr (assoc 40 (tblsearch "LTYPE" lt)))) (> pat 0.0))
    (setq lts (/ (* 0.3 sc k) (* pat (getvar "LTSCALE"))))
    (setq lts 1.0))
  (foreach s spans
    (setq d (- (zl:sv s "h") slab))
    (zl:pl (list (cons (zl:W (list x0 (zl:yd x0 d))) 0.0)
                 (cons (zl:W (list (zl:sv s "xo") (zl:yd (zl:sv s "xo") d))) 0.0))
           "rc" 256 nil (list (cons 6 lt) (cons 48 lts)))
    (setq x0 (zl:sv s "xo"))))

;; 梁頂線: 有上柱處斷開 (柱內不畫梁線)
(defun zl:topline (/ x)
  (setq x (if (and flat (= w0t "N")) w0 0.0))
  (foreach s spans
    (if (= (zl:sv s "ct") "N")
      (progn
        (zl:line (zl:W (list x (zl:ytop x))) (zl:W (list (zl:sv s "xe") (zl:ytop (zl:sv s "xe")))) "rc" 256)
        (setq x (zl:sv s "xo")))))
  (if (/= (zl:sv (last spans) "ct") "N")
    (zl:line (zl:W (list x (zl:ytop x)))
             (zl:W (list (zl:sv (last spans) "xo") (zl:ytop (zl:sv (last spans) "xo")))) "rc" 256)))

;;; =====================================================================
;;; 輸入表格 (DCL 由程式自動產生, 不需另附檔案)
;;; =====================================================================
(setq *zl:npg* 4)       ; 一頁顯示跨數
(setq *zl:maxn* 30)     ; 最多跨數
(setq *zl:msz* '("#3" "#4" "#5" "#6" "#7" "#8" "#9" "#10" "#11"))   ; 主筋號數選單
(setq *zl:ssz* '("#3" "#4" "#5" "#6"))                              ; 箍筋號數選單
(setq *zl:rows* '(("t1" . "TO 上層一") ("t2" . "TI 上層二") ("b1" . "BO 下層一")
                  ("b2" . "BI 下層二") ("st" . "S  箍筋")))
(setq *zl:mkeys* '("t1s" "t2s" "b1s" "b2s"))
(setq *zl:rebar* (append (apply 'append
                           (mapcar '(lambda (r) (mapcar '(lambda (x) (strcat (car r) x)) '("s" "l" "m" "r")))
                                   *zl:rows*))
                         '("m")))
(setq *zl:flds* (append '("nm" "bw" "h" "ls" "cw" "ct") *zl:rebar*))

;; 上次輸入 (同一次開啟 AutoCAD 期間有效)
(if (not (assoc "rcon" *zl:gen*))
  (setq *zl:gen* '(("bt" . "B") ("fold" . "1") ("slab" . "0") ("lcon" . "0") ("rcon" . "0") ("ang" . "21") ("w0" . "50") ("w0t" . "T") ("rbm" . "b1") ("rbw" . "30")
                   ("sc" . "50") ("unit" . "Cm") ("fc" . "280") ("fy" . "4200") ("ldn" . "0")
                   ("dim" . "1") ("syn" . "1"))))
(if (not (assoc "ct" (car *zl:spn*)))
  (setq *zl:spn* (list (mapcar 'cons *zl:flds*
                               '("RG8" "35" "60" "285" "50" "T"
                                 "#7" "3" "3" "3"  "#7" "2" "2" "2"
                                 "#7" "3" "3" "3"  "#7" "2" "2" "2"
                                 "#4" "10" "10" "10"  "2x2-#4")))))

;; 各梁種類可選的支承型式 ((代碼 . 名稱) ...)
(defun zl:stypes (b)
  (cond ((= b "F") '(("N" . "接柱") ("B" . "接梁")))
        ((= b "S") '(("B" . "接梁")))
        (T '(("T" . "接柱(頂層)") ("N" . "接柱(非頂層)") ("B" . "接梁")))))
;; 記錄的支承代碼 -> 該梁種類實際採用的代碼 (切換梁種類時不會遺失原選擇)
(defun zl:sty (b ct)
  (cond ((= b "S") "B") ((= ct "B") "B") ((= b "F") "N") (T ct)))

(defun zl:idx (x lst / i r)
  (setq i 0)
  (foreach y lst (if (and (null r) (= x y)) (setq r i)) (setq i (1+ i)))
  (if r r 0))

(defun zl:eb (key w)
  (strcat ": edit_box { key = \"" key "\"; edit_width = " (itoa w) "; fixed_width = true; }"))
(defun zl:pp (key w)
  (strcat ": popup_list { key = \"" key "\"; edit_width = " (itoa w) "; fixed_width = true; }"))
(defun zl:tx (s w)
  (strcat ": text { label = \"" s "\"; width = " (itoa w) "; fixed_width = true; }"))
(defun zl:lb (key s w)
  (strcat ": edit_box { key = \"" key "\"; label = \"" s "\"; edit_width = " (itoa w) "; }"))

(defun zl:dclfile (/ fn f i p)
  (setq fn (vl-filename-mktemp "zl.dcl") f (open fn "w"))
  (foreach x (list "zl : dialog { label = \"ZL 梁縱向配筋圖 - 輸入表格\";"
                   ": row {"
                   ": boxed_radio_row { label = \"梁種類\"; key = \"bt\";"
                   ": radio_button { key = \"F\"; label = \"地梁\"; }"
                   ": radio_button { key = \"B\"; label = \"大梁\"; }"
                   ": radio_button { key = \"S\"; label = \"小梁\"; } }"
                   ": boxed_row { label = \"跨數 (由左至右, 尺寸單位 cm)\";"
                   ": popup_list { key = \"ns\"; label = \"跨數\"; edit_width = 5; }"
                   ": toggle { key = \"syn\"; label = \"主筋號數整根同步\"; }"
                   ": button { key = \"all\"; label = \"第1跨配筋套用全部\"; }"
                   ": button { key = \"prv\"; label = \"< 上一頁\"; }"
                   ": button { key = \"nxt\"; label = \"下一頁 >\"; } }"
                   "}"
                   ": row {")
    (write-line x f))
  (setq i 0)
  (repeat *zl:npg*
    (setq p (strcat "c" (itoa i) "_"))
    (foreach x (list ": boxed_column {"
                     (strcat ": text { key = \"" p "tt\"; label = \"\"; width = 24; }")
                     ": row {" (zl:tx "梁編號" 12) (zl:eb (strcat p "nm") 18) "}"
                     ": row {" (zl:tx "寬b / 深h" 12) (zl:eb (strcat p "bw") 7) (zl:eb (strcat p "h") 7) "}"
                     ": row {" (zl:tx "淨跨 Ln" 12) (zl:eb (strcat p "ls") 18) "}"
                     ": row {" (zl:tx "左支承寬" 12) (zl:eb (strcat p "lw") 4) (zl:pp (strcat p "lt") 12) "}"
                     ": row {" (zl:tx "右支承寬" 12) (zl:eb (strcat p "cw") 4) (zl:pp (strcat p "ct") 12) "}"
                     ": row {" (zl:tx "" 12) (zl:tx "號數" 7) (zl:tx "左" 5) (zl:tx "中" 5) (zl:tx "右" 5) "}")
      (write-line x f))
    (foreach r (append *zl:order* '("st"))
      (write-line ": row {" f)
      (write-line (strcat ": text { key = \"" p r "_lb\"; label = \"" (cdr (assoc r *zl:rows*))
                          "\"; width = 12; fixed_width = true; }") f)
      (write-line (zl:pp (strcat p r "s") 5) f)
      (foreach x '("l" "m" "r") (write-line (zl:eb (strcat p r x) 4) f))
      (write-line "}" f))
    (foreach x (list ": row {" (zl:tx "M  腰筋" 12) (zl:eb (strcat p "m") 18) "}" "}")
      (write-line x f))
    (setq i (1+ i)))
  (foreach x (list "}"
                   ": text { label = \"主筋填根數 (0 = 無); 箍筋填間距 cm; 腰筋例 2x3-#4 = 2支x3排 (0 = 無); Enter = 跳到下一列\"; }"
                   ": text { label = \"折梁: 第1跨左支承 = 整根最左端, 左半其餘同右半; 地梁: 下層一 = 內排, 下層二 = 最外排 (只填下層一時為最外排)\"; }"
                   ": row {"
                   ": boxed_column { label = \"折梁 / 地梁\";"
                   ": toggle { key = \"fold\"; label = \"折梁 (不勾 = 平梁)\"; }"
                   (zl:lb "ang" "折梁角度 (度)" 7)
                   (zl:lb "rbm" "屋脊交接梁編號 (0=不畫)" 7)
                   (zl:lb "rbw" "屋脊交接梁寬" 7)
                   (zl:lb "slab" "地梁板厚 (cm, 0=無板)" 7) "}"
                   ": boxed_column { label = \"伸展長度\";"
                   (zl:lb "fc" "fc' (kgf/cm2)" 7)
                   (zl:lb "fy" "fy (kgf/cm2)" 7)
                   (zl:lb "ldn" "伸展長度 = ? db (0=自動)" 7) "}"
                   ": boxed_column { label = \"標註\";"
                   ": toggle { key = \"dim\"; label = \"標註伸展長度\"; }"
                   ": button { key = \"tbl\"; label = \"查看長度表...\"; } }"
                   ": boxed_column { label = \"梁端\";"
                   ": toggle { key = \"lcon\"; label = \"左端連續 (梁往左延續)\"; }"
                   ": toggle { key = \"rcon\"; label = \"右端連續 (梁往右延續)\"; }"
                   "spacer; }"
                   ": boxed_column { label = \"出圖\";"
                   (zl:lb "sc" "比例 1/" 7)
                   ": popup_list { key = \"unit\"; label = \"繪圖單位\"; edit_width = 6; }"
                   "spacer; }"
                   "}"
                   "errtile;"
                   "ok_cancel;"
                   "}")
    (write-line x f))
  (close f)
  fn)

;;; gen / sps = 對話框中的字串資料, pg = 本頁第一跨索引, lbt = 支承選單目前對應的梁種類

(defun zl:fill (key lst)
  (start_list key) (mapcar 'add_list lst) (end_list))

;; 支承選單目前值 -> 代碼; old = 原記錄 (該梁種類無法表達的原選擇予以保留)
(defun zl:rdsup (key old / v)
  (setq v (car (nth (atoi (get_tile key)) (zl:stypes lbt))))
  (if (or (null v) (= v (zl:sty lbt old))) old v))

;; 讀一個跨欄位
(defun zl:rd (p x old)
  (cond ((member x *zl:mkeys*) (nth (atoi (get_tile (strcat p x))) *zl:msz*))
        ((= x "sts") (nth (atoi (get_tile (strcat p x))) *zl:ssz*))
        ((= x "ct") (zl:rdsup (strcat p x) old))
        (T (get_tile (strcat p x)))))
;; 寫一個跨欄位
(defun zl:wr (p x v)
  (set_tile (strcat p x)
            (cond ((member x *zl:mkeys*) (itoa (zl:idx v *zl:msz*)))
                  ((= x "sts") (itoa (zl:idx v *zl:ssz*)))
                  ((= x "ct") (itoa (zl:idx (zl:sty lbt v) (mapcar 'car (zl:stypes lbt)))))
                  (T v))))

(defun zl:pull (/ i j)
  (foreach x '("fold" "ang" "rbm" "rbw" "slab" "lcon" "rcon" "fc" "fy" "ldn" "dim" "syn" "sc" "bt")
    (setq gen (zl:put x (get_tile x) gen)))
  (setq gen (zl:put "unit" (if (= (get_tile "unit") "1") "Mm" "Cm") gen) i 0 j -1)
  (if (= pg 0)
    (setq gen (zl:put "w0" (get_tile "c0_lw") gen)
          gen (zl:put "w0t" (zl:rdsup "c0_lt" (cdr (assoc "w0t" gen))) gen)))
  (setq sps (mapcar '(lambda (s)
                       (setq j (1+ j) i (- j pg))
                       (if (and (>= i 0) (< i *zl:npg*))
                         (foreach x *zl:flds*
                           (setq s (zl:put x (zl:rd (strcat "c" (itoa i) "_") x (cdr (assoc x s))) s))))
                       s)
                    sps)))

;; 左支承: 第1跨可填 (整根最左端, 折梁亦同), 其餘跨顯示前一跨的右支承
(defun zl:lefts (/ i p s w ty on)
  (setq i 0)
  (repeat *zl:npg*
    (setq p (strcat "c" (itoa i) "_") s (nth (+ pg i) sps) w "" ty "T" on nil)
    (cond ((null s))
          ((> (+ pg i) 0)
           (setq w (cdr (assoc "cw" (nth (+ pg i -1) sps))) ty (cdr (assoc "ct" (nth (+ pg i -1) sps)))))
          (T
           (setq w (cdr (assoc "w0" gen)) ty (cdr (assoc "w0t" gen)) on T)))
    (set_tile (strcat p "lw") w)
    (zl:wrl (strcat p "lt") ty)
    (mode_tile (strcat p "lw") (if on 0 1))
    (mode_tile (strcat p "lt") (if (and on (/= lbt "S")) 0 1))
    (setq i (1+ i))))
(defun zl:wrl (key ty)
  (set_tile key (itoa (zl:idx (zl:sty lbt ty) (mapcar 'car (zl:stypes lbt))))))

(defun zl:push (/ i s p)
  (set_tile "error" "")
  (setq i 0)
  (repeat *zl:npg*
    (setq s (nth (+ pg i) sps) p (strcat "c" (itoa i) "_"))
    (set_tile (strcat p "tt") (if s (strcat "第 " (itoa (+ pg i 1)) " 跨") "-"))
    (foreach x *zl:flds*
      (zl:wr p x (if s (cdr (assoc x s)) ""))
      (mode_tile (strcat p x) (if (and s (not (and (= x "ct") (= lbt "S")))) 0 1)))
    (setq i (1+ i)))
  (zl:lefts)
  (set_tile "ns" (itoa (1- (length sps))))
  (mode_tile "prv" (if (> pg 0) 0 1))
  (mode_tile "nxt" (if (< (+ pg *zl:npg*) (length sps)) 0 1)))

;; 依梁種類/角度開關欄位
(defun zl:modes ()
  (setq ridge (and (/= (get_tile "bt") "F") (= (get_tile "fold") "1")))
  (mode_tile "fold" (if (= (get_tile "bt") "F") 1 0))
  (foreach x '("ang" "rbm" "rbw") (mode_tile x (if ridge 0 1)))
  (mode_tile "slab" (if (= (get_tile "bt") "F") 0 1)))

;; 下層兩列的名稱: 地梁下層一為內排 (BI), 下層二為最外排 (BO)
(defun zl:blabels (/ i)
  (setq i 0)
  (repeat *zl:npg*
    (set_tile (strcat "c" (itoa i) "_b1_lb") (if (= lbt "F") "BI 下層一" "BO 下層一"))
    (set_tile (strcat "c" (itoa i) "_b2_lb") (if (= lbt "F") "BO 下層二" "BI 下層二"))
    (setq i (1+ i))))

;; 輸入格按 Enter: 跳到正下方一格 (Tab 仍為往右)
(setq *zl:down* '(("nm" . "bw") ("bw" . "ls") ("h" . "ls") ("ls" . "lw") ("lw" . "cw") ("cw" . "t1l")
                  ("t1l" . "t2l") ("t1m" . "t2m") ("t1r" . "t2r") ("t2l" . "b1l") ("t2m" . "b1m") ("t2r" . "b1r")
                  ("b1l" . "b2l") ("b1m" . "b2m") ("b1r" . "b2r") ("b2l" . "stl") ("b2m" . "stm") ("b2r" . "str")
                  ("stl" . "m") ("stm" . "m") ("str" . "m") ("m" . "nm")))
(defun zl:ebact (key reason / i f nx)
  (setq i (atoi (substr key 2 1)) f (substr key 4))
  (if (= f "cw") (zl:setsup))
  (if (= reason 1)
    (progn
      (setq nx (cdr (assoc f *zl:down*)))
      (if (and (= nx "lw") (> (+ pg i) 0)) (setq nx "cw"))
      (if (= f "m") (setq i (1+ i)))
      (if (and nx (< i *zl:npg*) (nth (+ pg i) sps))
        (mode_tile (strcat "c" (itoa i) "_" nx) 2)))))

;; 梁種類改變: 先存目前選擇, 再換支承選單
(defun zl:setbt (/ i n)
  (if lbt (zl:pull))
  (setq lbt (get_tile "bt") n (mapcar 'cdr (zl:stypes lbt)) i 0)
  (repeat *zl:npg*
    (zl:fill (strcat "c" (itoa i) "_lt") n)
    (zl:fill (strcat "c" (itoa i) "_ct") n)
    (setq i (1+ i)))
  (zl:modes)
  (zl:blabels)
  (zl:push))

(defun zl:setfold () (zl:pull) (zl:modes))
(defun zl:setsup () (zl:pull) (zl:lefts))

;; 主筋號數: 勾選同步時, 整根梁 (各跨各層) 一起改
(defun zl:setsize (v / i)
  (zl:pull)
  (if (= (get_tile "syn") "1")
    (progn
      (setq v (nth (atoi v) *zl:msz*) i 0)
      (setq sps (mapcar '(lambda (s) (foreach x *zl:mkeys* (setq s (zl:put x v s))) s) sps))
      (repeat *zl:npg*
        (if (nth (+ pg i) sps)
          (foreach x *zl:mkeys* (zl:wr (strcat "c" (itoa i) "_") x v)))
        (setq i (1+ i))))))

(defun zl:setn (n)
  (zl:pull)
  (while (< (length sps) n) (setq sps (append sps (list (last sps)))))
  (while (> (length sps) n) (setq sps (reverse (cdr (reverse sps)))))
  (while (>= pg n) (setq pg (- pg *zl:npg*)))
  (zl:push))

(defun zl:copyall (/ a)
  (zl:pull)
  (setq a (car sps)
        sps (mapcar '(lambda (s) (foreach x *zl:rebar* (setq s (zl:put x (cdr (assoc x a)) s))) s) sps))
  (zl:push))

(defun zl:page (d) (zl:pull) (setq pg (max 0 (+ pg (* d *zl:npg*)))) (zl:push))

(defun zl:table (/ fc fy ldn s)
  (setq fc (zl:num (get_tile "fc")) fy (zl:num (get_tile "fy")) ldn (zl:num (get_tile "ldn")))
  (if (and fc fy ldn (> fc 0.0) (> fy 0.0))
    (progn
      (setq s "單位 cm\n號數\tLd上\tLd下\tLdh")
      (foreach b *zl:bars*
        (setq s (strcat s "\n#" (itoa (car b)) "\t" (zl:n2s (zl:up (zl:ld (car b) T)))
                        "\t" (zl:n2s (zl:up (zl:ld (car b) nil)))
                        "\t" (zl:n2s (zl:up (zl:ldh (car b)))))))
      (alert s))
    (set_tile "error" "fc' / fy / 倍數 請填數字")))

;; 檢查全部欄位, 轉成數值. 全對傳回資料; 有錯設定 err = (訊息 欄位 跨索引)
(defun zl:parse (gen sps / out sout flat i s v b nm nums bad rng gv slab b1)
  (setq err nil)
  (defun bad (msg key idx) (if (null err) (setq err (list msg key idx))) 0.0)
  (defun rng (str lo hi nm key idx / v)
    (setq v (zl:num str))
    (if (and v (>= v lo) (<= v hi)) v
      (bad (strcat nm " 須為 " (zl:n2s lo) " ~ " (zl:n2s hi) " 的數字") key idx)))
  (defun gv (k) (cdr (assoc k gen)))
  (setq out (list (cons "bt" (gv "bt")) (cons "unit" (gv "unit")) (cons "dim" (gv "dim"))
                  (cons "w0t" (zl:sty (gv "bt") (gv "w0t"))) (cons "rbm" (zl:trim (gv "rbm")))
                  (cons "ang" (if (or (= (gv "bt") "F") (/= (gv "fold") "1"))
                                0.0
                                (rng (gv "ang") 1.0 70.0 "折梁角度 (平梁請取消勾選折梁)" "ang" nil)))))
  (setq flat (< (cdr (assoc "ang" out)) 0.01)
        slab (if (= (gv "bt") "F") (rng (gv "slab") 0.0 500.0 "地梁板厚" "slab" nil) 0.0)
        out  (append (list (cons "slab" slab) (cons "lcon" (= (gv "lcon") "1")) (cons "rcon" (= (gv "rcon") "1"))) out))
  (setq out (cons (cons "w0" (rng (gv "w0") 10.0 1000.0 "第1跨 左支承寬" "lw" 0)) out))
  (foreach x (append
               (if (not (or flat (zl:none (gv "rbm")))) '(("rbw" 5.0 500.0 "屋脊交接梁寬")))
               '(("sc" 1.0 10000.0 "比例") ("fc" 100.0 2000.0 "fc'") ("fy" 1000.0 10000.0 "fy")
                 ("ldn" 0.0 200.0 "伸展長度倍數")))
    (setq out (cons (cons (car x) (rng (gv (car x)) (cadr x) (caddr x) (nth 3 x) (car x) nil)) out)))
  (setq i 0)
  (foreach p sps
    (setq nm (strcat "第" (itoa (1+ i)) "跨 ")
          s (list (cons "nm" (zl:trim (cdr (assoc "nm" p))))
                  (cons "ct" (zl:sty (gv "bt") (cdr (assoc "ct" p))))
                  (cons "bw" (rng (cdr (assoc "bw" p)) 5.0 500.0 (strcat nm "梁寬 b") "bw" i))
                  (cons "h"  (rng (cdr (assoc "h" p)) 20.0 500.0 (strcat nm "梁深 h") "h" i))
                  (cons "ls" (rng (cdr (assoc "ls" p)) 30.0 100000.0 (strcat nm "淨跨") "ls" i))
                  (cons "cw" (rng (cdr (assoc "cw" p)) 10.0 1000.0 (strcat nm "右支承寬") "cw" i))))
    (if (and (> slab 0.0) (<= (cdr (assoc "h" s)) (+ slab *zl:wslab* (* 2.0 *zl:cover*))))
      (bad (strcat nm "梁深 h 須大於 板厚 + " (zl:n2s (+ *zl:wslab* (* 2.0 *zl:cover*)))) "h" i))
    (foreach r '("t1" "t2" "b1" "b2")
      (setq nums nil)
      (foreach x '("l" "m" "r")
        (setq v (zl:trim (cdr (assoc (strcat r x) p))) v (if (= v "") 0.0 (zl:num v)))
        (if (or (null v) (< v 0.0) (> v 99.0) (/= v (fix v)))
          (setq v (bad (strcat nm (cdr (assoc r *zl:rows*)) " 根數須為 0 或正整數") (strcat r x) i)))
        (setq nums (append nums (list (fix v)))))
      (setq s (append s (list (cons r (cons (zl:size (cdr (assoc (strcat r "s") p))) nums))))))
    (setq s (append s (list (cons "stp" (list (zl:size (cdr (assoc "sts" p)))
                                              (rng (cdr (assoc "stl" p)) 1.0 100.0 (strcat nm "箍筋左間距") "stl" i)
                                              (rng (cdr (assoc "stm" p)) 1.0 100.0 (strcat nm "箍筋中間距") "stm" i)
                                              (rng (cdr (assoc "str" p)) 1.0 100.0 (strcat nm "箍筋右間距") "str" i)))))
          v (zl:trim (cdr (assoc "m" p))))
    (if (not (zl:none v))
      (if (setq b (zl:waistp v))
        (setq s (append s (list (cons "m" v) (cons "wst" b))))
        (bad (strcat nm "腰筋格式例 2x3-#4 (2支x3排), 0 = 無") "m" i)))
    ;; 地梁: 下層一為內排, 下層二為最外排 (下層二全為 0 時, 下層一即最外排)
    (if (and (= (gv "bt") "F") (zl:has (cdr (assoc "b2" s))))
      (setq b1 (cdr (assoc "b1" s)) s (zl:put "b1" (cdr (assoc "b2" s)) (zl:put "b2" b1 s))))
    (setq sout (append sout (list s)) i (1+ i)))
  (if (null err) (cons (cons "spans" sout) out)))

;; 按確定
(defun zl:accept (/ d)
  (zl:pull)
  (if (setq d (zl:parse gen sps))
    (progn (setq dat d) (done_dialog 1))
    (progn
      (if (caddr err)
        (progn (setq pg (* *zl:npg* (/ (caddr err) *zl:npg*))) (zl:push)))
      (set_tile "error" (car err))
      (mode_tile (if (caddr err)
                   (strcat "c" (itoa (- (caddr err) pg)) "_" (cadr err))
                   (cadr err)) 2))))

;; 開啟表格; 按確定傳回資料, 取消傳回 nil
(defun zl:dialog (/ fn id gen sps pg dat err ok lbt ridge p)
  (setq gen *zl:gen* sps *zl:spn* pg 0 fn (zl:dclfile) id (load_dialog fn))
  (if (and (> id 0) (new_dialog "zl" id))
    (progn
      (start_list "ns")
      (setq ok 0)
      (repeat *zl:maxn* (add_list (itoa (setq ok (1+ ok)))))
      (end_list)
      (zl:fill "unit" '("cm" "mm"))
      (setq ok 0)
      (repeat *zl:npg*
        (setq p (strcat "c" (itoa ok) "_") ok (1+ ok))
        (foreach x *zl:mkeys*
          (zl:fill (strcat p x) *zl:msz*)
          (action_tile (strcat p x) "(zl:setsize $value)"))
        (zl:fill (strcat p "sts") *zl:ssz*)
        (action_tile (strcat p "ct") "(zl:setsup)")
        (foreach x (append '("nm" "bw" "h" "ls" "lw" "cw" "m")
                           (vl-remove-if-not '(lambda (k) (wcmatch k "t#[lmr],b#[lmr],st[lmr]")) *zl:rebar*))
          (action_tile (strcat p x) "(zl:ebact $key $reason)")))
      (foreach x '("fold" "ang" "rbm" "rbw" "slab" "lcon" "rcon" "fc" "fy" "ldn" "dim" "syn" "sc" "bt")
        (set_tile x (cdr (assoc x gen))))
      (set_tile "unit" (if (= (cdr (assoc "unit" gen)) "Mm") "1" "0"))
      (zl:setbt)
      (action_tile "bt" "(zl:setbt)")
      (action_tile "fold" "(zl:setfold)")
      (action_tile "ns" "(zl:setn (1+ (atoi $value)))")
      (action_tile "all" "(zl:copyall)")
      (action_tile "prv" "(zl:page -1)")
      (action_tile "nxt" "(zl:page 1)")
      (action_tile "tbl" "(zl:table)")
      (action_tile "accept" "(zl:accept)")
      (action_tile "cancel" "(done_dialog 0)")
      (setq ok (start_dialog))
      (unload_dialog id)
      (if (= ok 1) (setq *zl:gen* gen *zl:spn* sps)))
    (princ "\n** 無法開啟輸入表格 **"))
  (vl-file-delete fn)
  (if (= ok 1) dat))

;;; =====================================================================
;;; 繪圖. dat = zl:parse 傳回的資料, base = 插入點. 傳回提醒訊息清單
;;; =====================================================================
(defun zl:draw (dat base / bt ang flat w0 w0t rbm rbw sc k fc fy ldn spans warns slab lcon rcon xt dsty
                           th sn cs tn c g rb hl ht hs eb s0 h0 x lst xs xe xo i nx hh
                           lowy ttl stirn sups exts sd rot rdir updir yt yc lt lts pat pt tb wd ytt msg)
  (setq bt (zl:sv dat "bt") ang (zl:sv dat "ang") flat (< ang 0.01) w0 (zl:sv dat "w0") w0t (zl:sv dat "w0t")
        rbm (zl:sv dat "rbm") rbw (zl:sv dat "rbw") sc (zl:sv dat "sc")
        k (if (= (zl:sv dat "unit") "Mm") 10.0 1.0)
        fc (zl:sv dat "fc") fy (zl:sv dat "fy") ldn (zl:sv dat "ldn") spans (zl:sv dat "spans")
        slab (zl:sv dat "slab") lcon (zl:sv dat "lcon") rcon (zl:sv dat "rcon"))

  ;; ---------- 準備 ----------
  (zl:layer "rc" 15 "Continuous")
  (zl:layer "STEEL" 1 "Continuous")
  (zl:layer "labels" 15 "Continuous")
  (zl:layer "2" 2 "Continuous")
  (zl:layer "text" 3 "Continuous")
  (zl:layer "1-I" 5 "Continuous")
  (zl:style "romans" "romans.shx")
  (zl:style "romand" "romand.shx")

  (setq th (if flat 0.0 (/ (* ang pi) 180.0))
        sn (sin th) cs (cos th) tn (/ sn cs)
        c  *zl:cover* g *zl:gap* rb *zl:bendr*
        hl (* 0.25 sc)          ; 標註字高 (cm)
        ht (* 0.45 sc)          ; 梁名字高
        hs (* 0.16 sc)          ; 交接梁字高
        eb (* 0.18 sc)          ; 折斷線大小
        xt (* 1.5 hl)           ; 梁往外延續時, 柱外畫到折斷線的長度
        dsty (zl:dimsty))       ; 尺寸標註型式

  ;; 各跨位置: xs=梁起點(屋脊或前一柱外面) xe=柱內面 xo=柱外面
  (setq x (if flat w0 0.0) lst nil)
  (foreach s spans
    (setq xs x xe (+ x (zl:sv s "ls")) xo (+ xe (zl:sv s "cw"))
          lst (append lst (list (append s (list (cons "xs" xs) (cons "xe" xe) (cons "xo" xo)))))
          x xo))
  (setq spans lst)
  (zl:merge)
  (setq s0 (car spans) h0 (zl:sv s0 "h"))

  ;; ---------- 繪製 (折梁左右兩側, 平梁單側) ----------
  (foreach sd (if flat '(1) '(1 -1))
    (setq rot   (cond (flat 0.0) ((= sd 1) (- (* 2.0 pi) th)) (T th))
          rdir  (list (cos rot) (sin rot) 0.0)
          updir (list (- (sin rot)) (cos rot) 0.0)
          sups nil exts nil)
    ;; 折梁左半: 依右半鏡射, 但最外端支承採左支承的寬度及型式
    (if (= sd -1)
      (setq s     (last spans)
            spans (append (reverse (cdr (reverse spans)))
                          (list (zl:put "cw" w0 (zl:put "ct" w0t (zl:put "xo" (+ (zl:sv s "xe") w0) s)))))))
    (zl:topline)
    ;; 平梁左端支承
    (if flat (zl:support -1 0.0 w0 (if lcon (zl:yd 0.0 h0) (zl:ytop 0.0)) (zl:yd w0 h0) h0 w0t))
    ;; 各跨梁底及其外端支承
    (setq i 0)
    (foreach s spans
      (setq hh (zl:sv s "h") xs (zl:sv s "xs") xe (zl:sv s "xe") xo (zl:sv s "xo")
            nx (nth (1+ i) spans))
      (zl:line (zl:W (list xs (zl:yd xs hh))) (zl:W (list xe (zl:yd xe hh))) "rc" 256)
      (zl:support i xe xo (zl:yd xe hh)
                  (cond (nx (zl:yd xo (zl:sv nx "h"))) ((zl:econt "R") (zl:yd xo hh)) (T (zl:ytop xo)))
                  hh (zl:sv s "ct"))
      (setq i (1+ i)))
    ;; 最外端往外延續
    (if (zl:econt "R") (zl:contend xo (+ xo xt) hh))
    (if (and flat lcon) (zl:contend 0.0 (- xt) h0))
    (if (and (= bt "F") (> slab 0.0)) (zl:slabline))
    ;; 主筋、腰筋
    (foreach typ '(0 1 2 3) (zl:bars typ))
    (zl:waist)
    ;; 箍筋、標示、梁名稱位置
    (setq i 0)
    (foreach s spans
      (zl:spanlab s i)
      (if (or (> i 0) flat (= sd 1))
        (setq ttl (cons (list sd (if (and (= i 0) (not flat))
                                    0.0
                                    (/ (+ (zl:sv s "xs") (zl:sv s "xe")) 2.0))
                              s)
                        ttl)))
      (setq i (1+ i)))
    (if (= (zl:sv dat "dim") "1") (zl:dims)))

  (setq sd 1)
  ;; ---------- 屋脊交接梁 (虛線) ----------
  (if (and (not flat) (not (zl:none rbm)))
    (progn
      (setq yt (- (/ c cs))
            yc (+ (- (/ h0 cs)) (/ rbw 2.0))
            lt (zl:ltype "DASHED"))
      (if (and (/= lt "Continuous")
               (setq pat (cdr (assoc 40 (tblsearch "LTYPE" lt))))
               (> pat 0.0))
        (setq lts (/ (* 0.3 sc k) (* pat (getvar "LTSCALE"))))
        (setq lts 1.0))
      (if (< yc yt)
        (progn
          (zl:pl (list (cons (zl:W (list (/ rbw 2.0) yc)) 0.0)
                       (cons (zl:W (list (/ rbw 2.0) yt)) 0.0)
                       (cons (zl:W (list (/ rbw -2.0) yt)) 0.0)
                       (cons (zl:W (list (/ rbw -2.0) yc)) 1.0))
                 "1-I" 256 T (list (cons 6 lt) (cons 48 lts)))
          (zl:txt (zl:W (list 0.0 (/ (+ yt yc) 2.0))) (* hs k) 0.0 rbm "labels" 3 "romans" "MC")))))

  ;; ---------- 梁名稱 (同一高程, 在折斷線及標註下方) ----------
  (setq ytt (- lowy eb (* 1.5 ht)))
  (foreach tt ttl
    (setq sd (car tt) s (caddr tt)
          pt (zl:W (list (cadr tt) ytt)))
    (zl:txt pt (* ht k) 0.0
            (strcat (zl:sv s "nm") " (" (zl:n2s (zl:sv s "bw")) "x" (zl:n2s (zl:sv s "h")) ")")
            "text" 3 "romand" "C")
    (setq tb (textbox (entget (entlast)))
          wd (- (car (cadr tb)) (car (car tb))))
    (zl:line (list (- (car pt) (/ wd 2.0) (* 0.4 ht k)) (- (cadr pt) (* 0.17 ht k)) 0.0)
             (list (+ (car pt) (/ wd 2.0) (* 0.4 ht k)) (- (cadr pt) (* 0.17 ht k)) 0.0)
             "text" 3))

  (setq msg (strcat "\n完成: " (cdr (assoc bt '(("F" . "地梁") ("B" . "大梁") ("S" . "小梁")))) " "
                    (if flat "平梁" (strcat "折梁 " (zl:n2s ang) "度"))
                    ", " (itoa (length spans)) " 跨 ->"))
  (foreach x stirn
    (setq msg (strcat msg " " (car x) " 箍筋 " (if (cdr x) (itoa (cdr x)) "--") ";")))
  (princ msg)
  (foreach x warns (princ (strcat "\n  ※ " x)))
  warns)

;;; =====================================================================
;; 取得輸入資料 (方向鍵版另有定義)
(defun zl:getdata () (zl:dialog))

(defun c:ZL (/ *error* undo oce dat base wn)
  (defun *error* (msg)
    ;; command-s 從 AutoCAD 2012 才有, 更舊的版本用 command
    (if undo (if command-s (command-s "_.UNDO" "_E") (command "_.UNDO" "_E")))
    (if oce (setvar "CMDECHO" oce))
    (if (and msg (not (wcmatch (strcase msg) "*CANCEL*,*EXIT*,*BREAK*,*取消*")))
      (princ (strcat "\n錯誤: " msg)))
    (princ))

  (if (setq dat (zl:getdata))
    (progn
      (initget 1)
      (setq base (getpoint (if (< (zl:sv dat "ang") 0.01)
                             "\n指定梁左端頂點 (左支承外側梁頂) 位置: "
                             "\n指定屋脊梁頂點位置: ")))
      (setq oce (getvar "CMDECHO"))
      (setvar "CMDECHO" 0)
      (command "_.UNDO" "_BE")
      (setq undo T)
      (setq wn (zl:draw dat base))
      (command "_.UNDO" "_E")
      (setq undo nil)
      (setvar "CMDECHO" oce)
      (if wn (alert (apply 'strcat (cons "已畫完, 請檢查下列項目:\n"
                                         (mapcar '(lambda (x) (strcat "\n- " x)) wn)))))))
  (princ))


;;; =====================================================================
;;; 方向鍵版: 輸入表格改用 Windows 視窗 (Windows 內建 PowerShell 顯示)
;;;   視窗內方向鍵 / Enter 移動輸入格; 電腦無法執行 PowerShell 時自動改用 AutoCAD 表格
;;; =====================================================================
(defun zl:wjoin (lst sep / s)
  (setq s (car lst))
  (foreach x (cdr lst) (setq s (strcat s sep x)))
  (if s s ""))

;; 以 Tab 分隔的一行
(defun zl:wline (f lst)
  (write-line (zl:wjoin (mapcar '(lambda (x) (if x x "")) lst) "\t") f))

(defun zl:wsplit (s / p out)
  (while (setq p (vl-string-search "\t" s))
    (setq out (cons (substr s 1 p) out) s (substr s (+ p 2))))
  (reverse (cons s out)))

;; 寫給視窗的資料: 常數、目前輸入值、上次的錯誤
(defun zl:wwrite (fn gen sps err / f i)
  (setq f (open fn "w"))
  (zl:wline f (list "c" "msz" (zl:wjoin *zl:msz* ",")))
  (zl:wline f (list "c" "ssz" (zl:wjoin *zl:ssz* ",")))
  (zl:wline f (list "c" "flds" (zl:wjoin *zl:flds* ",")))
  (zl:wline f (list "c" "rebar" (zl:wjoin *zl:rebar* ",")))
  (zl:wline f (list "c" "maxn" (itoa *zl:maxn*)))
  (foreach b '("F" "B" "S")
    (zl:wline f (list "c" (strcat "stc_" b) (zl:wjoin (mapcar 'car (zl:stypes b)) ",")))
    (zl:wline f (list "c" (strcat "stn_" b) (zl:wjoin (mapcar 'cdr (zl:stypes b)) ","))))
  (zl:wline f (list "c" "bars" (zl:wjoin (mapcar '(lambda (b) (strcat (itoa (car b)) ":" (rtos (caddr b) 2 4))) *zl:bars*) ",")))
  (foreach x (list (cons "kd1" *zl:kd1*) (cons "kd2" *zl:kd2*) (cons "ktop" *zl:ktop*) (cons "kdh" *zl:kdh*))
    (zl:wline f (list "c" (car x) (rtos (cdr x) 2 4))))
  (foreach x gen (zl:wline f (list "g" (car x) (cdr x))))
  (setq i 0)
  (foreach s sps
    (foreach x s (zl:wline f (list "s" (itoa i) (car x) (cdr x))))
    (setq i (1+ i)))
  (if err (zl:wline f (list "e" (car err) (cadr err) (if (caddr err) (itoa (caddr err)) ""))))
  (close f))

;; 讀視窗結果: 傳回 ("ok" gen sps) / ("cancel") / nil (無結果)
(defun zl:wread (fn gen / f ln p st ns sps i)
  (if (setq f (open fn "r"))
    (progn
      (while (setq ln (read-line f))
        (setq p (zl:wsplit ln))
        (cond ((= (car p) "r") (setq st (cadr p)))
              ((= (car p) "g") (setq gen (zl:put (cadr p) (caddr p) gen)))
              ((= (car p) "s")
               (setq i (atoi (cadr p)))
               (setq ns (zl:put i (zl:put (caddr p) (if (cadddr p) (cadddr p) "") (cdr (assoc i ns))) ns)))))
      (close f)
      (setq i 0)
      (while (assoc i ns) (setq sps (append sps (list (cdr (assoc i ns)))) i (1+ i)))
      (cond ((= st "cancel") (list st))
            ((and (= st "ok") sps) (list st gen sps))))))

;; 開啟 Windows 表格; 按確定傳回資料, 取消傳回 nil, 無法開啟傳回 'fail
(defun zl:wdialog (/ gen sps err fp fi fo f ws res r d e)
  (setq gen *zl:gen* sps *zl:spn*
        fp (vl-filename-mktemp "zl" nil ".ps1")
        fi (vl-filename-mktemp "zl" nil ".txt")
        fo (strcat fi ".out")
        f  (open fp "w"))
  (foreach x *zl:ps* (write-line x f))
  (close f)
  (setq ws (vl-catch-all-apply 'vlax-create-object '("WScript.Shell")))
  (if (or (null ws) (vl-catch-all-error-p ws)) (setq res 'fail ws nil))
  (while (null res)
    (zl:wwrite fi gen sps err)
    (if (findfile fo) (vl-file-delete fo))
    (vl-catch-all-apply 'vlax-invoke-method
      (list ws 'Run (strcat "powershell.exe -NoProfile -ExecutionPolicy Bypass -STA -File \""
                            fp "\" \"" fi "\" \"" fo "\"")
            0 :vlax-true))
    (setq r (if (findfile fo) (zl:wread fo gen)))
    (cond
      ((null r)
       (if (and (findfile (strcat fo ".err")) (setq f (open (strcat fo ".err") "r")))
         (progn (if (setq e (read-line f)) (princ (strcat "\n  " e))) (close f)))
       (setq res 'fail))
      ((= (car r) "cancel") (setq res 'cancel))
      (T
       (setq gen (cadr r) sps (caddr r))
       (if (setq d (zl:parse gen sps))
         (setq res d *zl:gen* gen *zl:spn* sps)))))
  (foreach x (list fp fi fo (strcat fo ".err") (strcat fo ".log")) (if (findfile x) (vl-file-delete x)))
  (if ws (vlax-release-object ws))
  (if (= res 'cancel) nil res))

(defun zl:getdata (/ r)
  (setq r (zl:wdialog))
  (if (= r 'fail)
    (progn (princ "\n** 無法開啟 Windows 表格 (PowerShell), 改用 AutoCAD 表格 **") (zl:dialog))
    r))

;; Windows 表格的 PowerShell 程式 (執行時寫到暫存資料夾)
(setq *zl:ps* (list
  "# ZL 輸入表格 (方向鍵版) -- 由 ZL 產生於暫存資料夾, 用完即刪"
  "# 參數: 輸入資料檔 輸出資料檔 (ANSI, 每行以 Tab 分隔)"
  "$fin = $args[0]; $fout = $args[1]"
  "$enc = [System.Text.Encoding]::Default"
  "$ErrorActionPreference = 'Stop'"
  "trap { try { [System.IO.File]::WriteAllText($fout + '.err', ($_ | Out-String), $enc) } catch {}; exit 2 }"
  "Add-Type -AssemblyName System.Windows.Forms"
  "Add-Type -AssemblyName System.Drawing"
  "[System.Windows.Forms.Application]::EnableVisualStyles()"
  "# 事件中的程式錯誤: 記錄並顯示在紅字區, 不彈出 .NET 錯誤視窗"
  "[System.Windows.Forms.Application]::SetUnhandledExceptionMode('CatchException')"
  "[System.Windows.Forms.Application]::add_ThreadException({ param($o, $ev)"
  "  try { $lbErr.Text = '程式錯誤: ' + $ev.Exception.Message } catch {}"
  "  try { [System.IO.File]::AppendAllText($fout + '.log', ($ev.Exception | Format-List * -Force | Out-String) + ($ev.Exception.ErrorRecord.ScriptStackTrace | Out-String), $enc) } catch {}"
  "})"
  ""
  "# ---------- 讀入資料 ----------"
  "$GEN = @{}; $CONST = @{}; $SPV = New-Object System.Collections.ArrayList"
  "$ERRM = ''; $EKEY = ''; $EIDX = -1"
  "foreach ($ln in [System.IO.File]::ReadAllLines($fin, $enc)) {"
  "  $p = $ln.Split([char]9)"
  "  if ($p[0] -eq 'c') { $CONST[$p[1]] = $p[2] }"
  "  elseif ($p[0] -eq 'g') { $GEN[$p[1]] = $p[2] }"
  "  elseif ($p[0] -eq 's') { $i = [int]$p[1]; while ($SPV.Count -le $i) { [void]$SPV.Add(@{}) }; $SPV[$i][$p[2]] = $p[3] }"
  "  elseif ($p[0] -eq 'e') { $ERRM = $p[1]; $EKEY = $p[2]; if ($p[3] -ne '') { $EIDX = [int]$p[3] } }"
  "}"
  "$MSZ = $CONST['msz'].Split(','); $SSZ = $CONST['ssz'].Split(',')"
  "$FLDS = $CONST['flds'].Split(','); $REBAR = $CONST['rebar'].Split(',')"
  "$MAXN = [int]$CONST['maxn']"
  "$MKEYS = @('t1s', 't2s', 'b1s', 'b2s')"
  "$ROWS = @('t1', 't2', 'b1', 'b2', 'st')"
  "$RLAB = @{ 't1' = 'TO 上層一'; 't2' = 'TI 上層二'; 'b1' = 'BO 下層一'; 'b2' = 'BI 下層二'; 'st' = 'S  箍筋' }"
  ""
  "function Sty($b, $ct) {"
  "  if ($b -eq 'S') { return 'B' }"
  "  if ($ct -eq 'B') { return 'B' }"
  "  if ($b -eq 'F') { return 'N' }"
  "  return $ct"
  "}"
  "function Codes($b) { return ,($CONST['stc_' + $b].Split(',')) }"
  "function Names($b) { return ,($CONST['stn_' + $b].Split(',')) }"
  "function Idx($arr, $v) { $i = [array]::IndexOf($arr, $v); if ($i -lt 0) { 0 } else { $i } }"
  "function GetG($k) { if ($GEN.ContainsKey($k) -and $null -ne $GEN[$k]) { [string]$GEN[$k] } else { '' } }"
  ""
  "# ---------- 視窗 ----------"
  "$form = New-Object System.Windows.Forms.Form"
  "$form.Text = 'ZL 梁縱向配筋圖 - 輸入表格 (方向鍵版)'"
  "$form.Font = New-Object System.Drawing.Font('Microsoft JhengHei UI', 9)"
  "$form.StartPosition = 'CenterScreen'"
  "$form.FormBorderStyle = 'FixedDialog'"
  "$form.MaximizeBox = $false; $form.MinimizeBox = $false"
  "$form.TopMost = $true"
  "$form.ClientSize = New-Object System.Drawing.Size(1190, 668)"
  ""
  "function Pt($x, $y) { New-Object System.Drawing.Point($x, $y) }"
  "function Add($type, $parent, $x, $y, $w, $h, $text) {"
  "  $c = New-Object ('System.Windows.Forms.' + $type)"
  "  $c.Location = Pt $x $y"
  "  $c.Size = New-Object System.Drawing.Size($w, $h)"
  "  if ($null -ne $text) { $c.Text = $text }"
  "  if ($type -eq 'ComboBox') { $c.DropDownStyle = 'DropDownList'; $c.MaxDropDownItems = 12 }"
  "  if ($type -eq 'Label') { $c.TextAlign = 'MiddleLeft' }"
  "  $parent.Controls.Add($c)"
  "  return $c"
  "}"
  ""
  "# 上方: 梁種類, 跨數"
  "$gbT = Add 'GroupBox' $form 8 4 300 52 '梁種類'"
  "$rF = Add 'RadioButton' $gbT 14 20 80 24 '地梁'"
  "$rB = Add 'RadioButton' $gbT 108 20 80 24 '大梁'"
  "$rS = Add 'RadioButton' $gbT 202 20 80 24 '小梁'"
  "$gbN = Add 'GroupBox' $form 316 4 866 52 '跨數 (由左至右, 尺寸單位 cm)'"
  "[void](Add 'Label' $gbN 12 20 40 24 '跨數')"
  "$cbN = Add 'ComboBox' $gbN 54 21 60 24 $null"
  "for ($i = 1; $i -le $MAXN; $i++) { [void]$cbN.Items.Add([string]$i) }"
  "$chSyn = Add 'CheckBox' $gbN 134 20 160 24 '主筋號數整根同步'"
  "$btAll = Add 'Button' $gbN 304 18 170 28 '第1跨配筋套用全部'"
  ""
  "# 各跨 (可左右捲動)"
  "$pnl = Add 'Panel' $form 8 60 1174 346 $null"
  "$pnl.AutoScroll = $true"
  "$RH = 24"
  "$CX = @(82, 136, 184, 232); $CW = @(50, 44, 44, 44)"
  "$BOXES = New-Object System.Collections.ArrayList"
  "$CTL = New-Object System.Collections.ArrayList        # 每跨 鍵 -> 控制項"
  "$CTYP = New-Object System.Collections.ArrayList         # 每跨 右支承代碼"
  "$NAV = @{}                                            # 控制項 -> (跨 列 起欄 迄欄)"
  "$GRID = @{}                                           # \"跨,列,欄\" -> 控制項"
  "$script:gcol = 0; $script:filling = $false; $script:bt = 'B'; $script:W0T = (GetG 'w0t')"
  "$script:done = $false; $script:kbuf = ''; $script:ktime = [DateTime]::MinValue"
  "$script:emode = $false                               # 格內編輯 (F2 / Home / End / 滑鼠點入): 左右鍵移動游標"
  ""
  "function RowY($r) { if ($r -ge 5) { 18 + ($r + 1) * $RH } else { 18 + $r * $RH } }"
  "function Lab($gb, $r, $t) { $l = Add 'Label' $gb 4 ((RowY $r) - 2) 78 22 $t; return $l }"
  "function Cell($type, $gb, $s, $r, $a, $b) {"
  "  $x = $CX[$a]; $w = $CX[$b] + $CW[$b] - $x"
  "  $c = Add $type $gb $x ((RowY $r) - 2) $w 22 $null"
  "  $NAV[$c] = @($s, $r, $a, $b)"
  "  for ($k = $a; $k -le $b; $k++) { $GRID[\"$s,$r,$k\"] = $c }"
  "  $c.Add_Enter({ param($o, $ev) Entered $o })"
  "  $c.Add_KeyDown({ param($o, $ev) GridKey $o $ev })"
  "  if ($type -eq 'TextBox') { $c.Add_MouseDown({ $script:emode = $true }) }"
  "  if ($type -eq 'ComboBox') { $c.Add_KeyPress({ param($o, $ev) ComboChar $o $ev }) }"
  "  return $c"
  "}"
  "function Entered($o) {"
  "  $script:emode = $false"
  "  $n = $NAV[$o]"
  "  if ($null -ne $n -and ($script:gcol -lt $n[2] -or $script:gcol -gt $n[3])) { $script:gcol = $n[2] }"
  "  if ($o -is [System.Windows.Forms.TextBox]) { $o.SelectAll() }"
  "}"
  ""
  "function AddSpan {"
  "  $s = $BOXES.Count"
  "  $gb = New-Object System.Windows.Forms.GroupBox"
  "  $gb.Text = '第 ' + ($s + 1) + ' 跨'"
  "  $gb.Location = Pt (2 + $s * 286) 0"
  "  $gb.Size = New-Object System.Drawing.Size(280, 322)"
  "  $pnl.Controls.Add($gb)"
  "  [void]$BOXES.Add($gb)"
  "  $h = @{}"
  "  [void](Lab $gb 0 '梁編號');   $h['nm'] = Cell 'TextBox' $gb $s 0 0 3"
  "  [void](Lab $gb 1 '寬b / 深h'); $h['bw'] = Cell 'TextBox' $gb $s 1 0 1; $h['h'] = Cell 'TextBox' $gb $s 1 2 3"
  "  [void](Lab $gb 2 '淨跨 Ln');  $h['ls'] = Cell 'TextBox' $gb $s 2 0 3"
  "  [void](Lab $gb 3 '左支承寬'); $h['lw'] = Cell 'TextBox' $gb $s 3 0 0; $h['lt'] = Cell 'ComboBox' $gb $s 3 1 3"
  "  [void](Lab $gb 4 '右支承寬'); $h['cw'] = Cell 'TextBox' $gb $s 4 0 0; $h['ct'] = Cell 'ComboBox' $gb $s 4 1 3"
  "  $y = 18 + 5 * $RH"
  "  $j = 0"
  "  foreach ($t in @('號數', '左', '中', '右')) { $l = Add 'Label' $gb $CX[$j] $y $CW[$j] 20 $t; $l.TextAlign = 'MiddleCenter'; $j++ }"
  "  $r = 5"
  "  foreach ($row in $ROWS) {"
  "    $h[$row + '_lb'] = Lab $gb $r $RLAB[$row]"
  "    $h[$row + 's'] = Cell 'ComboBox' $gb $s $r 0 0"
  "    $h[$row + 'l'] = Cell 'TextBox' $gb $s $r 1 1"
  "    $h[$row + 'm'] = Cell 'TextBox' $gb $s $r 2 2"
  "    $h[$row + 'r'] = Cell 'TextBox' $gb $s $r 3 3"
  "    $r++"
  "  }"
  "  [void](Lab $gb 10 'M  腰筋'); $h['m'] = Cell 'TextBox' $gb $s 10 0 3"
  "  foreach ($k in $MKEYS) { foreach ($v in $MSZ) { [void]$h[$k].Items.Add($v) }; $h[$k].Add_SelectedIndexChanged({ param($o, $ev) SizeChanged $o }) }"
  "  foreach ($v in $SSZ) { [void]$h['sts'].Items.Add($v) }"
  "  $h['cw'].Add_TextChanged({ UpdateLefts })"
  "  $h['ct'].Add_SelectedIndexChanged({ param($o, $ev) SupChanged $o })"
  "  if ($s -eq 0) { $h['lt'].Add_SelectedIndexChanged({ param($o, $ev) SupChanged $o }) }"
  "  [void]$CTL.Add($h)"
  "  [void]$CTYP.Add('T')"
  "}"
  ""
  "# 一跨的值 (字串)"
  "function ReadSpan($s) {"
  "  $h = $CTL[$s]; $v = @{}"
  "  foreach ($k in $FLDS) {"
  "    if ($k -eq 'ct') { $v[$k] = $CTYP[$s] }"
  "    elseif ($h[$k] -is [System.Windows.Forms.ComboBox]) { $v[$k] = [string]$h[$k].SelectedItem }"
  "    else { $v[$k] = $h[$k].Text.Replace([string][char]9, ' ') }"
  "  }"
  "  return $v"
  "}"
  "function FillSpan($s, $v) {"
  "  $script:filling = $true"
  "  $h = $CTL[$s]"
  "  foreach ($k in $FLDS) {"
  "    $x = ''; if ($v.ContainsKey($k) -and $null -ne $v[$k]) { $x = [string]$v[$k] }"
  "    if ($k -eq 'ct') { if ($x -eq '') { $x = 'T' }; $CTYP[$s] = $x }"
  "    elseif ($k -eq 'sts') { $h[$k].SelectedIndex = Idx $SSZ $x }"
  "    elseif ($MKEYS -contains $k) { $h[$k].SelectedIndex = Idx $MSZ $x }"
  "    else { $h[$k].Text = $x }"
  "  }"
  "  $script:filling = $false"
  "}"
  "function FillSup($cb, $code) {"
  "  $cb.Items.Clear()"
  "  foreach ($n in (Names $script:bt)) { [void]$cb.Items.Add($n) }"
  "  $cb.SelectedIndex = Idx (Codes $script:bt) (Sty $script:bt $code)"
  "}"
  "# 支承選單 -> 代碼; 該梁種類無法表達的原選擇予以保留"
  "function RdSup($cb, $old) {"
  "  $v = (Codes $script:bt)[$cb.SelectedIndex]"
  "  if ($v -eq (Sty $script:bt $old)) { return $old } else { return $v }"
  "}"
  "function SupChanged($o) {"
  "  if ($script:filling) { return }"
  "  for ($s = 0; $s -lt $CTL.Count; $s++) {"
  "    if ($CTL[$s]['ct'] -eq $o) { $CTYP[$s] = RdSup $o $CTYP[$s] }"
  "    if ($s -eq 0 -and $CTL[0]['lt'] -eq $o) { $script:W0T = RdSup $o $script:W0T }"
  "  }"
  "  UpdateLefts"
  "}"
  "# 左支承: 第1跨可填, 其餘跨顯示前一跨的右支承"
  "function UpdateLefts {"
  "  $old = $script:filling; $script:filling = $true"
  "  for ($s = 0; $s -lt $CTL.Count; $s++) {"
  "    $h = $CTL[$s]"
  "    if ($s -eq 0) {"
  "      FillSup $h['lt'] $script:W0T"
  "      $h['lw'].Enabled = $true; $h['lt'].Enabled = ($script:bt -ne 'S')"
  "    } else {"
  "      $h['lw'].Text = $CTL[$s - 1]['cw'].Text"
  "      FillSup $h['lt'] $CTYP[$s - 1]"
  "      $h['lw'].Enabled = $false; $h['lt'].Enabled = $false"
  "    }"
  "  }"
  "  $script:filling = $old"
  "}"
  "function SizeChanged($o) {"
  "  if ($script:filling -or -not $chSyn.Checked) { return }"
  "  $script:filling = $true"
  "  foreach ($h in $CTL) { foreach ($k in $MKEYS) { $h[$k].SelectedIndex = $o.SelectedIndex } }"
  "  $script:filling = $false"
  "}"
  "function Modes {"
  "  $ridge = ($script:bt -ne 'F') -and $chFold.Checked"
  "  $chFold.Enabled = ($script:bt -ne 'F')"
  "  foreach ($c in @($tbAng, $tbRbm, $tbRbw)) { $c.Enabled = $ridge }"
  "  $tbSlab.Enabled = ($script:bt -eq 'F')"
  "}"
  "function SetBt($b) {"
  "  $script:bt = $b"
  "  $script:filling = $true"
  "  for ($s = 0; $s -lt $CTL.Count; $s++) {"
  "    $h = $CTL[$s]"
  "    FillSup $h['ct'] $CTYP[$s]"
  "    $h['ct'].Enabled = ($b -ne 'S')"
  "    if ($b -eq 'F') { $h['b1_lb'].Text = 'BI 下層一'; $h['b2_lb'].Text = 'BO 下層二' }"
  "    else { $h['b1_lb'].Text = 'BO 下層一'; $h['b2_lb'].Text = 'BI 下層二' }"
  "  }"
  "  $script:filling = $false"
  "  UpdateLefts"
  "  Modes"
  "}"
  "function SetN($n) {"
  "  while ($CTL.Count -lt $n) {"
  "    $v = ReadSpan ($CTL.Count - 1)"
  "    AddSpan"
  "    $s = $CTL.Count - 1"
  "    FillSpan $s $v"
  "    $script:filling = $true; FillSup $CTL[$s]['ct'] $CTYP[$s]; $CTL[$s]['ct'].Enabled = ($script:bt -ne 'S'); $script:filling = $false"
  "    if ($script:bt -eq 'F') { $CTL[$s]['b1_lb'].Text = 'BI 下層一'; $CTL[$s]['b2_lb'].Text = 'BO 下層二' }"
  "  }"
  "  while ($CTL.Count -gt $n) {"
  "    $s = $CTL.Count - 1"
  "    foreach ($c in @($CTL[$s].Values)) { if ($NAV.ContainsKey($c)) { $NAV.Remove($c) } }"
  "    foreach ($k in @($GRID.Keys)) { if ($k.StartsWith(\"$s,\")) { $GRID.Remove($k) } }"
  "    $gb = $BOXES[$s]; $pnl.Controls.Remove($gb); $gb.Dispose()"
  "    $BOXES.RemoveAt($s); $CTL.RemoveAt($s); $CTYP.RemoveAt($s)"
  "  }"
  "  UpdateLefts"
  "}"
  ""
  "# 提示"
  "$hint = Add 'Label' $form 8 410 1174 54 (\"主筋填根數 (0 = 無); 箍筋填間距 cm; 腰筋例 2x3-#4 = 2支x3排 (0 = 無)`r`n\" +"
  "  \"方向鍵 / Enter 移動輸入格 (要在格內移動游標: 按 F2 或用滑鼠點格子); 號數選單直接打數字 (例 7、10), 支承選單按 PageUp / PageDown 或 Alt+↓ 換`r`n\" +"
  "  \"折梁: 第1跨左支承 = 整根最左端, 左半其餘同右半; 地梁: 下層一 = 內排, 下層二 = 最外排 (只填下層一時為最外排)\")"
  "$hint.TextAlign = 'TopLeft'"
  ""
  "# 下方各區"
  "$GC = @{}"
  "function GRow($gb, $y, $key, $text, $lw) {"
  "  [void](Add 'Label' $gb 10 $y $lw 22 $text)"
  "  $t = Add 'TextBox' $gb ($lw + 14) $y 76 22 $null"
  "  $t.Text = GetG $key"
  "  $GC[$key] = $t"
  "  $t.Add_Enter({ param($o, $ev) $o.SelectAll() })"
  "  $t.Add_KeyDown({ param($o, $ev) PlainKey $o $ev })"
  "  return $t"
  "}"
  "$y0 = 468"
  "$gbF = Add 'GroupBox' $form 8 $y0 300 150 '折梁 / 地梁'"
  "$chFold = Add 'CheckBox' $gbF 10 20 280 22 '折梁 (不勾 = 平梁)'"
  "$tbAng = GRow $gbF 45 'ang' '折梁角度 (度)' 190"
  "$tbRbm = GRow $gbF 70 'rbm' '屋脊交接梁編號 (0=不畫)' 190"
  "$tbRbw = GRow $gbF 95 'rbw' '屋脊交接梁寬' 190"
  "$tbSlab = GRow $gbF 120 'slab' '地梁板厚 (cm, 0=無板)' 190"
  "$gbL = Add 'GroupBox' $form 316 $y0 270 150 '伸展長度'"
  "$tbFc = GRow $gbL 24 'fc' \"fc' (kgf/cm2)\" 160"
  "$tbFy = GRow $gbL 54 'fy' 'fy (kgf/cm2)' 160"
  "$tbLdn = GRow $gbL 84 'ldn' '伸展長度 = ? db (0=自動)' 160"
  "$gbD = Add 'GroupBox' $form 594 $y0 190 150 '標註'"
  "$chDim = Add 'CheckBox' $gbD 10 22 170 22 '標註伸展長度'"
  "$btTbl = Add 'Button' $gbD 10 110 170 28 '查看長度表...'"
  "$gbE = Add 'GroupBox' $form 792 $y0 200 150 '梁端'"
  "$chL = Add 'CheckBox' $gbE 10 22 185 22 '左端連續 (梁往左延續)'"
  "$chR = Add 'CheckBox' $gbE 10 52 185 22 '右端連續 (梁往右延續)'"
  "$gbO = Add 'GroupBox' $form 1000 $y0 182 150 '出圖'"
  "$tbSc = GRow $gbO 24 'sc' '比例 1/' 70"
  "[void](Add 'Label' $gbO 10 56 70 22 '繪圖單位')"
  "$cbU = Add 'ComboBox' $gbO 84 56 76 22 $null"
  "[void]$cbU.Items.Add('cm'); [void]$cbU.Items.Add('mm')"
  "$lbErr = Add 'Label' $form 8 626 940 34 $ERRM"
  "$lbErr.ForeColor = [System.Drawing.Color]::Red"
  "$btOk = Add 'Button' $form 1000 630 86 30 '確定'"
  "$btNo = Add 'Button' $form 1096 630 86 30 '取消'"
  "$form.CancelButton = $btNo"
  ""
  "# ---------- 初值 ----------"
  "for ($s = 0; $s -lt $SPV.Count; $s++) { AddSpan; FillSpan $s $SPV[$s] }"
  "if ($CTL.Count -eq 0) { AddSpan }"
  "$CTL[0]['lw'].Text = GetG 'w0'"
  "$chFold.Checked = ((GetG 'fold') -eq '1'); $chDim.Checked = ((GetG 'dim') -eq '1'); $chSyn.Checked = ((GetG 'syn') -eq '1')"
  "$chL.Checked = ((GetG 'lcon') -eq '1'); $chR.Checked = ((GetG 'rcon') -eq '1')"
  "if ((GetG 'unit') -eq 'Mm') { $cbU.SelectedIndex = 1 } else { $cbU.SelectedIndex = 0 }"
  "$script:filling = $true; $cbN.SelectedIndex = $CTL.Count - 1; $script:filling = $false"
  "$bt0 = GetG 'bt'; if ($bt0 -eq '') { $bt0 = 'B' }"
  "if ($bt0 -eq 'F') { $rF.Checked = $true } elseif ($bt0 -eq 'S') { $rS.Checked = $true } else { $rB.Checked = $true }"
  "SetBt $bt0"
  ""
  "# ---------- 事件 ----------"
  "foreach ($rdo in @($rF, $rB, $rS)) {"
  "  $rdo.Add_CheckedChanged({ param($o, $ev)"
  "    if ($o.Checked) { if ($o -eq $rF) { SetBt 'F' } elseif ($o -eq $rS) { SetBt 'S' } else { SetBt 'B' } } })"
  "}"
  "$chFold.Add_CheckedChanged({ Modes })"
  "$cbN.Add_SelectedIndexChanged({ if (-not $script:filling) { SetN ($cbN.SelectedIndex + 1) } })"
  "$btAll.Add_Click({"
  "  $v = ReadSpan 0"
  "  for ($s = 1; $s -lt $CTL.Count; $s++) {"
  "    $w = ReadSpan $s"
  "    foreach ($k in $REBAR) { $w[$k] = $v[$k] }"
  "    FillSpan $s $w"
  "  }"
  "})"
  "function Num($t) { $d = 0.0; if ([double]::TryParse($t, [ref]$d)) { return $d } else { return $null } }"
  "function Up5($v) { $n = [math]::Floor($v / 5.0); if ($v / 5.0 - $n -gt 1e-6) { $n++ }; return 5 * $n }"
  "$btTbl.Add_Click({"
  "  $fc = Num $tbFc.Text; $fy = Num $tbFy.Text; $ldn = Num $tbLdn.Text"
  "  if ($null -eq $fc -or $null -eq $fy -or $null -eq $ldn -or $fc -le 0 -or $fy -le 0) { $lbErr.Text = \"fc' / fy / 倍數 請填數字\"; return }"
  "  $s = \"單位 cm`r`n號數`tLd上`tLd下`tLdh\""
  "  foreach ($b in $CONST['bars'].Split(',')) {"
  "    $q = $b.Split(':'); $n = [int]$q[0]; $db = [double]$q[1]"
  "    $k = [double]$CONST['kd2']; if ($n -le 6) { $k = [double]$CONST['kd1'] }"
  "    $r = $fy / [math]::Sqrt($fc) * $db"
  "    if ($ldn -gt 0) { $lt = $ldn * $db; $lb = $ldn * $db }"
  "    else { $lt = [math]::Max(30.0, $k * $r * [double]$CONST['ktop']); $lb = [math]::Max(30.0, $k * $r) }"
  "    $lh = [math]::Max([math]::Max(15.0, 8.0 * $db), [double]$CONST['kdh'] * $r)"
  "    $s += \"`r`n#$n`t\" + (Up5 $lt) + \"`t\" + (Up5 $lb) + \"`t\" + (Up5 $lh)"
  "  }"
  "  [void][System.Windows.Forms.MessageBox]::Show($form, $s, '伸展長度表')"
  "})"
  ""
  "# 方向鍵: 輸入格依畫面上下左右移動 (各跨相連)"
  "function AtEdge($c, $dir) {"
  "  if (-not ($c -is [System.Windows.Forms.TextBox])) { return $true }"
  "  if ($c.SelectionLength -eq $c.TextLength) { return $true }"
  "  if ($dir -eq 'L') { return ($c.SelectionStart -eq 0 -and $c.SelectionLength -eq 0) }"
  "  return ($c.SelectionStart -eq $c.TextLength -and $c.SelectionLength -eq 0)"
  "}"
  "function Target($c, $dir) {"
  "  $n = $NAV[$c]; $s = $n[0]; $r = $n[1]; $a = $n[2]; $b = $n[3]; $ns = $CTL.Count"
  "  if ($dir -eq 'L' -or $dir -eq 'R') {"
  "    if ($dir -eq 'R') { $g = 4 * $s + $b + 1 } else { $g = 4 * $s + $a - 1 }"
  "    while ($g -ge 0 -and $g -lt 4 * $ns) {"
  "      $ss = [int][math]::Floor($g / 4); $cc = $g - 4 * $ss"
  "      $t = $GRID[\"$ss,$r,$cc\"]"
  "      if ($null -ne $t -and $t.Enabled) { $script:gcol = $cc; return $t }"
  "      if ($null -eq $t) { if ($dir -eq 'R') { $g++ } else { $g-- }; continue }"
  "      $m = $NAV[$t]"
  "      if ($dir -eq 'R') { $g = 4 * $ss + $m[3] + 1 } else { $g = 4 * $ss + $m[2] - 1 }"
  "    }"
  "    return $null"
  "  }"
  "  $cc = $script:gcol; if ($cc -lt $a -or $cc -gt $b) { $cc = $a }"
  "  while ($true) {"
  "    if ($dir -eq 'D') { $r++; if ($r -gt 10) { $r = 0; $s++ } } else { $r--; if ($r -lt 0) { $r = 10; $s-- } }"
  "    if ($s -lt 0 -or $s -ge $ns) { return $null }"
  "    $t = $GRID[\"$s,$r,$cc\"]"
  "    if ($null -ne $t -and $t.Enabled) { $script:gcol = $cc; return $t }"
  "  }"
  "}"
  "function Go($t) {"
  "  if ($null -eq $t) { return }"
  "  [void]$t.Focus()"
  "  if ($t -is [System.Windows.Forms.TextBox]) { $t.SelectAll() }"
  "}"
  "# 方向鍵: 每個輸入格自己處理 (知道自己是哪一格), 依畫面上下左右移動, 各跨相連"
  "function GridKey($c, $e) {"
  "  if ($e.Alt -or $e.Control) { return }"
  "  if ($c -is [System.Windows.Forms.ComboBox] -and $c.DroppedDown) { return }"
  "  $k = $e.KeyCode"
  "  if (($k -eq 'PageUp' -or $k -eq 'PageDown') -and $c -is [System.Windows.Forms.ComboBox]) {"
  "    $i = $c.SelectedIndex + $(if ($k -eq 'PageUp') { -1 } else { 1 })"
  "    if ($i -ge 0 -and $i -lt $c.Items.Count) { $c.SelectedIndex = $i }"
  "    $e.SuppressKeyPress = $true; $e.Handled = $true; return"
  "  }"
  "  $tb = $c -is [System.Windows.Forms.TextBox]"
  "  if ($tb -and $k -eq 'F2') {"
  "    $script:emode = $true; $c.SelectionStart = $c.TextLength; $c.SelectionLength = 0"
  "    $e.SuppressKeyPress = $true; $e.Handled = $true; return"
  "  }"
  "  if ($tb -and ($k -eq 'Home' -or $k -eq 'End')) { $script:emode = $true; return }"
  "  $dir = $null"
  "  if ($k -eq 'Up') { $dir = 'U' }"
  "  elseif ($k -eq 'Down' -or $k -eq 'Return') { $dir = 'D' }"
  "  elseif ($k -eq 'Left' -and -not $e.Shift) { if (-not ($tb -and $script:emode) -or (AtEdge $c 'L')) { $dir = 'L' } }"
  "  elseif ($k -eq 'Right' -and -not $e.Shift) { if (-not ($tb -and $script:emode) -or (AtEdge $c 'R')) { $dir = 'R' } }"
  "  if ($null -eq $dir) { return }"
  "  $e.SuppressKeyPress = $true; $e.Handled = $true"
  "  Go (Target $c $dir)"
  "}"
  "# 下方一般欄位: 上下鍵 / Enter 換欄"
  "function PlainKey($c, $e) {"
  "  $k = $e.KeyCode"
  "  if ($e.Alt -or $e.Control -or -not ($k -eq 'Up' -or $k -eq 'Down' -or $k -eq 'Return')) { return }"
  "  [void]$form.SelectNextControl($c, ($k -ne 'Up'), $true, $true, $true)"
  "  $e.SuppressKeyPress = $true; $e.Handled = $true"
  "}"
  "# 號數選單: 直接打數字 (例 7、10)"
  "function ComboChar($c, $e) {"
  "  if (-not [char]::IsDigit($e.KeyChar)) { return }"
  "  $e.Handled = $true"
  "  $now = [DateTime]::Now"
  "  if (($now - $script:ktime).TotalMilliseconds -gt 1000) { $script:kbuf = '' }"
  "  $script:ktime = $now"
  "  $script:kbuf += [string]$e.KeyChar"
  "  $i = $c.Items.IndexOf('#' + $script:kbuf)"
  "  if ($i -lt 0) { $script:kbuf = [string]$e.KeyChar; $i = $c.Items.IndexOf('#' + $script:kbuf) }"
  "  if ($i -ge 0) { $c.SelectedIndex = $i }"
  "}"
  ""
  "# ---------- 確定 / 取消 ----------"
  "function B01($x) { if ($x) { '1' } else { '0' } }"
  "function Save($st) {"
  "  $out = New-Object System.Collections.ArrayList"
  "  [void]$out.Add(\"r`t\" + $st)"
  "  if ($st -eq 'ok') {"
  "    $GEN['bt'] = $script:bt; $GEN['fold'] = B01 $chFold.Checked; $GEN['dim'] = B01 $chDim.Checked; $GEN['syn'] = B01 $chSyn.Checked"
  "    $GEN['lcon'] = B01 $chL.Checked; $GEN['rcon'] = B01 $chR.Checked"
  "    if ($cbU.SelectedIndex -eq 1) { $GEN['unit'] = 'Mm' } else { $GEN['unit'] = 'Cm' }"
  "    foreach ($k in @($GC.Keys)) { $GEN[$k] = $GC[$k].Text.Replace([string][char]9, ' ') }"
  "    $GEN['w0'] = $CTL[0]['lw'].Text.Replace([string][char]9, ' '); $GEN['w0t'] = $script:W0T"
  "    foreach ($k in @($GEN.Keys)) { [void]$out.Add(\"g`t\" + $k + \"`t\" + $GEN[$k]) }"
  "    for ($s = 0; $s -lt $CTL.Count; $s++) {"
  "      $v = ReadSpan $s"
  "      foreach ($k in $FLDS) { [void]$out.Add(\"s`t\" + $s + \"`t\" + $k + \"`t\" + $v[$k]) }"
  "    }"
  "  }"
  "  [System.IO.File]::WriteAllLines($fout, [string[]]$out.ToArray(), $enc)"
  "}"
  "$btOk.Add_Click({ Save 'ok'; $script:done = $true; $form.Close() })"
  "$form.Add_FormClosing({ if (-not $script:done) { Save 'cancel'; $script:done = $true } })"
  "$form.Add_Shown({"
  "  # 以隱藏方式啟動時, 視窗第一次顯示會被系統藏起來: 隱藏再顯示一次"
  "  $form.Visible = $false; $form.Visible = $true"
  "  $form.Activate()"
  "  $t = $null"
  "  if ($EKEY -ne '') {"
  "    if ($EIDX -ge 0 -and $EIDX -lt $CTL.Count) { $t = $CTL[$EIDX][$EKEY] } elseif ($GC.ContainsKey($EKEY)) { $t = $GC[$EKEY] }"
  "  }"
  "  if ($null -eq $t) { $t = $CTL[0]['nm'] }"
  "  if ($NAV.ContainsKey($t)) { $script:gcol = $NAV[$t][2]; $pnl.ScrollControlIntoView($t) }"
  "  Go $t"
  "})"
  "$ErrorActionPreference = 'Continue'"
  "[void]$form.ShowDialog()"))

(princ "\nZL_方向鍵版.lsp 已載入. 指令: ZL (地梁/大梁/小梁 縱向配筋圖, 表格輸入)")
(princ)
