;;;; fix.lisp — parinfer 式 indent-mode 最小括号修复器。
;;;; 策略：删行内多余 ')'（栈下溢）；顶层形式边界（结构行 indent0 且行首 col0 开括号）
;;;; 闭合残留开括号于上一代码行末；**缩进回退边界**（结构行 indent <= 某未闭开括号的列）
;;;; 同样闭合——中段缺闭括号据此补在缺陷处而非 EOF；EOF 补齐剩余。不做逐行 auto-close
;;;; （真实 CL 缩进不规则，逐行 parinfer 会误删合法闭括号）。缩进回退候选须过「不增删除
;;;; 既有闭括号、不增孤儿缩进形式」双闸，否则退回纯顶层候选（同列对齐绑定续行不是边界）。
;;;; 修复前后以 %scan 门禁，复检仍不平衡则回退原文；字符串/块注释/竖线错误拒修。
(in-package #:cl-paren-fix)

;;; ---- 词法扫描：括号事件 + 每行元信息 ----

(defun %tokenize (text)
  "返回 (values events lines nlines)。
events: ((:open|:close abs-idx line-0 col-0) ...) 仅真括号。
lines: 每行 (indent code-end starts-nonnormal-p has-code-p)，indent=-1 表示空行。"
  (let* ((n (length text))
         (i 0) (state 0) (depth 0)
         (line 0) (line-start 0)
         (events nil)
         (lines (list (list -1 0 nil nil)))
         (cur (first lines)))
    (flet ((set-indent (idx)
             (when (= (first cur) -1)
               (setf (first cur) (- idx line-start))))
           (mark-code (end-idx)
             (setf (second cur) end-idx)
             (setf (fourth cur) t))
           (newline (idx)
             (setf line (1+ line) line-start (1+ idx))
             (setf cur (list -1 (1+ idx) (or (= state 2) (= state 3)) nil))
             (push cur lines)))
      (loop while (< i n) do
        (let ((c (schar text i)))
          (cond
            ((= state 0)
             (cond
               ((char= c #\Newline) (newline i) (incf i))
               ((member c '(#\Space #\Tab #\Return)) (incf i))
               ((char= c #\;)
                (set-indent i)
                (let ((j (position #\Newline text :start i)))
                  (setf i (if j j n))))
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\|))
                (set-indent i) (setf state 2 depth 1) (incf i 2))
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\\))
                (set-indent i) (incf i 2)
                (when (< i n)
                  (if (alpha-char-p (schar text i))
                      (loop while (and (< i n)
                                       (let ((ch (schar text i)))
                                         (or (alphanumericp ch) (char= ch #\-) (char= ch #\_))))
                            do (incf i))
                      (incf i)))
                (mark-code i))
               ((char= c #\") (set-indent i) (setf state 3) (incf i))
               ((char= c #\|) (set-indent i) (setf state 4) (incf i))
               ((char= c #\\) (set-indent i) (incf i 2) (mark-code i))
               ((char= c #\()
                (set-indent i)
                (push (list :open i line (- i line-start)) events)
                (mark-code (1+ i)) (incf i))
               ((char= c #\))
                (set-indent i)
                (push (list :close i line (- i line-start)) events)
                (mark-code (1+ i)) (incf i))
               (t (set-indent i) (incf i)
                  (loop while (and (< i n)
                                   (let ((ch (schar text i)))
                                     (not (or (member ch '(#\Space #\Tab #\Return #\Newline
                                                           #\( #\) #\" #\; #\| #\\))
                                              (and (char= ch #\#) (< (1+ i) n)
                                                   (member (schar text (1+ i))
                                                           '(#\| #\\) :test #'char=))))))
                        do (incf i))
                  (mark-code i))))
            ((= state 1)
             (let ((j (position #\Newline text :start i)))
               (setf i (if j j n) state 0)))
            ((= state 2)
             (cond
               ((char= c #\Newline) (newline i) (incf i))
               ((and (char= c #\#) (< (1+ i) n) (char= (schar text (1+ i)) #\|))
                (incf depth) (incf i 2))
               ((and (char= c #\|) (< (1+ i) n) (char= (schar text (1+ i)) #\#))
                (decf depth) (incf i 2)
                (when (zerop depth) (setf state 0) (mark-code i)))
               (t (incf i))))
            ((= state 3)
             (cond
               ((char= c #\Newline) (newline i) (incf i))
               ((char= c #\\) (incf i 2))
               ((char= c #\") (setf state 0) (incf i) (mark-code i))
               (t (incf i))))
            (t
             (cond
               ((char= c #\\) (incf i 2))
               ((char= c #\|) (setf state 0) (incf i) (mark-code i))
               (t (incf i)))))))
      (values (nreverse events) (nreverse lines) (1+ line)))))

;;; ---- indent-mode 最小修复：生成插入/删除编辑 ----

(defun %repair (events lines nlines &key (dedent t))
  "返回 (values inserts deletes orphans)。inserts: (abs-idx . count)；deletes: abs-idx 列表；
orphans: 「栈已空却仍出现 indent>0 的结构行开括号」次数——缩进回退提前闭合把后续
合法形式挤成孤儿顶层形式的信号，供 fix-text 择优。
dedent=t 时额外在「缩进回退边界」闭合（本行 indent <= 未闭开括号的列）；
dedent=nil 退回纯顶层边界+EOF 策略，供 fix-text 做「不增删除、不增孤儿」对照。"
  (let ((ev-by-line (make-array nlines :initial-element nil))
        (stack nil)
        (inserts nil)
        (deletes nil)
        (orphans 0)
        (last-code nil))
    (dolist (e events)
      (push e (aref ev-by-line (third e))))
    (loop for ln from 0 below nlines do
      (let ((info (nth ln lines))
            (evs (nreverse (aref ev-by-line ln))))
        (let ((indent (first info))
              (code-end (second info))
              (structural (and (not (third info)) (>= (first info) 0))))
          (when (and evs structural (zerop indent) stack
                     (eq (first (first evs)) :open)
                     (zerop (fourth (first evs))))
            (loop while stack do
              (pop stack)
              (push (cons (or last-code code-end) 1) inserts)))
          (when (and dedent structural (fourth info) stack)
            (loop while (and stack (<= indent (cdar stack))) do
              (pop stack)
              (push (cons (or last-code code-end) 1) inserts)))
          (when (and structural (fourth info) (null stack) (plusp indent)
                     evs (eq (first (first evs)) :open))
            (incf orphans))
          (dolist (e evs)
            (if (eq (first e) :open)
                (push (cons (second e) (fourth e)) stack)
                (if stack
                    (pop stack)
                    (push (second e) deletes))))
          (when (fourth info)
            (setf last-code code-end)))))
    (loop while stack do
      (pop stack)
      (push (cons (or last-code 0) 1) inserts))
    (values inserts deletes orphans)))

(defun %apply-edits (text inserts deletes)
  (let ((ins (make-hash-table :test 'eql))
        (del (make-hash-table :test 'eql))
        (n (length text)))
    (dolist (p inserts) (incf (gethash (car p) ins 0) (cdr p)))
    (dolist (i deletes) (setf (gethash i del) t))
    (with-output-to-string (o)
      (loop for i from 0 below n do
        (let ((k (gethash i ins)))
          (when k (loop repeat k do (write-char #\) o))))
        (unless (gethash i del)
          (write-char (schar text i) o)))
      (let ((k (gethash n ins)))
        (when k (loop repeat k do (write-char #\) o)))))))

(defun %read-text (path)
  "以 UTF-8 读取整个文件为字符串，保留原始换行（read-sequence，不做行规范化）。"
  (with-open-file (s path :direction :input :external-format :utf-8)
    (with-output-to-string (o)
      (let ((buf (make-string 4096)))
        (loop for n = (read-sequence buf s)
              while (plusp n)
              do (write-string buf o :end n))))))

;;; ---- 对外接口 ----

(defun fix-text (text)
  "修复 CL 源码文本的括号不平衡。返回 (values fixed-text changes)。
平衡输入原样返回 changes=NIL；含字符串/块注释/竖线错误→拒修（原文+SKIP 说明）；
修复后复检仍不平衡→回退原文（FAIL 说明）。changes 为编辑描述列表供审阅。
策略：删多余 ')'；顶层形式边界闭合；**缩进回退边界闭合**（结构行 indent <= 某未闭
开括号的列 → 该开括号闭合于上一代码行末）；EOF 补齐剩余。缩进回退候选仅在
「删除既有闭括号数」与「孤儿缩进形式数」都不超过纯顶层候选时采纳——作者写出的
闭括号比缩进更可信，且同列对齐的绑定续行（如 (let* ((a 1) 换行后同列的 (b 2))）
不是边界，提前闭合会把缺口就地吸收、把后续合法形式挤成孤儿顶层形式。
能力边界：末尾闭括号数量错误保证精确还原；中段少闭括号按缩进边界推断，
仍不保证恢复原意图结构，修复后须审阅 diff。"
  (let ((errs (%scan text)))
    (cond
      ((null errs) (values text nil))
      ((some (lambda (e) (member (car e) '(:string :block :bar))) errs)
       (values text (list "SKIP: 字符串/块注释/竖线错误须手工修")))
      (t
       (multiple-value-bind (events lines nlines) (%tokenize text)
         (declare (ignore nlines))
         (let* ((nl (length lines))
                (cand (multiple-value-list (%repair events lines nl)))
                (base (multiple-value-list (%repair events lines nl :dedent nil)))
                (use-dedent (and (<= (length (second cand)) (length (second base)))
                                 (<= (third cand) (third base))))
                (inserts (first (if use-dedent cand base)))
                (deletes (second (if use-dedent cand base)))
                (fixed (%apply-edits text inserts deletes)))
           (if (%scan fixed)
               (values text (list "FAIL: 修复后复检仍不平衡，回退原文"))
               (values fixed
                       (append (mapcar (lambda (p) (format nil "INSERT ~D ')' @~D" (cdr p) (car p)))
                                       inserts)
                               (mapcar (lambda (i) (format nil "DELETE ')' @~D" i)) deletes))))))))))

(defun fix-file (path &key dry-run)
  "读文件→修复→（非 dry-run 且有改动时）UTF-8 写回。返回 (values changed-p changes)。
dry-run=t 只预览不写盘。"
  (let ((text (%read-text path)))
    (multiple-value-bind (fixed changes) (fix-text text)
      (let ((changed (not (string= fixed text))))
        (when (and changed (not dry-run))
          (with-open-file (s path :direction :output :if-exists :supersede
                                  :external-format :utf-8)
            (write-string fixed s)))
        (values changed changes)))))