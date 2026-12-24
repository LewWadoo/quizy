;;; quizy.el --- Play questions from an Org database -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Eugene
;; Version: 0.1
;; Package-Requires: ((emacs "27.1"))
;; Keywords: games, org

;;; Commentary:

;; Run `M-x quizy' to choose a category and answer questions from
;; data/quizy.org.  The database uses Org headings with ANSWER1-4,
;; CORRECT, CATEGORY, and optional IMAGE_LINK properties.

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'seq)
(require 'subr-x)
(require 'widget)

(defgroup quizy nil
  "Answer questions from an Org Mode database."
  :group 'games)

(defcustom quizy-database-file
  (expand-file-name "data/quizy.org"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Path to the Org file containing quiz questions."
  :type 'file
  :group 'quizy)

(defface quizy-correct-face
  '((t (:inherit success :weight bold)))
  "Face used for the correct answer."
  :group 'quizy)

(defface quizy-incorrect-face
  '((t (:inherit error :weight bold)))
  "Face used for an incorrect selection."
  :group 'quizy)

(defface quizy-most-questions-face
  '((t (:inherit success :weight bold)))
  "Face used for categories with the most questions."
  :group 'quizy)

(defface quizy-least-questions-face
  '((t (:inherit warning :weight bold)))
  "Face used for categories with the fewest questions."
  :group 'quizy)

(cl-defstruct (quizy-question (:constructor quizy-question-create))
  title category answers correct image id)

(defconst quizy--random-category "Случайный вопрос"
  "Display name for the unfiltered question choice.")

(defconst quizy--uninitialized-deck :uninitialized
  "Marker for a quiz whose question deck has not been shuffled yet.")

(defvar-local quizy--questions nil)
(defvar-local quizy--database-file nil)
(defvar-local quizy--category nil)
(defvar-local quizy--question-deck quizy--uninitialized-deck)
(defvar-local quizy--question-total 0)
(defvar-local quizy--question-number 0)
(defvar-local quizy--current-question nil)
(defvar-local quizy--current-answers nil)
(defvar-local quizy--current-correct nil)
(defvar-local quizy--selected-answer nil)

(defun quizy--property-from-text (text property)
  "Return PROPERTY's value from an Org entry's property drawer in TEXT."
  (when (string-match
         (concat "^:" (regexp-quote property) ":[ \t]*\\(.*\\)$")
         text)
    (string-trim (match-string 1 text))))

(defun quizy-load-database (&optional file)
  "Return the questions in FILE, or `quizy-database-file' if omitted.
Question headings with an ANSWER1 property must have four nonempty
answers, a category, and a CORRECT value from 1 through 4."
  (let ((database (expand-file-name (or file quizy-database-file))))
    (unless (file-readable-p database)
      (user-error "Quiz database is not readable: %s" database))
    (with-temp-buffer
      (insert-file-contents database)
      (org-mode)
      (let (questions)
        (org-element-map (org-element-parse-buffer) 'headline
          (lambda (headline)
            (let* ((begin (org-element-property :begin headline))
                   (title-end
                    (save-excursion
                      (goto-char begin)
                      (forward-line 1)
                      (point)))
                   (entry-end
                    (save-excursion
                      (goto-char title-end)
                      (if (re-search-forward "^\\*+ " nil t)
                          (match-beginning 0)
                        (point-max))))
                   (entry-text (buffer-substring-no-properties
                                title-end entry-end))
                   (answer1 (quizy--property-from-text entry-text "ANSWER1")))
              (when answer1
                (let* ((title (org-element-property :raw-value headline))
                     (category (quizy--property-from-text
                                entry-text "CATEGORY"))
                     (answers
                      (mapcar (lambda (number)
                                (quizy--property-from-text
                                 entry-text (format "ANSWER%d" number)))
                              '(1 2 3 4)))
                     (correct (quizy--property-from-text
                               entry-text "CORRECT"))
                     (image (quizy--property-from-text
                             entry-text "IMAGE_LINK"))
                     (id (quizy--property-from-text entry-text "ID")))
                (unless (and (not (string-empty-p (or category "")))
                             (cl-every (lambda (answer)
                                         (not (string-empty-p
                                               (string-trim (or answer "")))))
                                       answers)
                             (member correct '("1" "2" "3" "4")))
                  (user-error "Invalid quiz entry at line %d: %s"
                              (line-number-at-pos begin) title))
                (push (quizy-question-create
                       :title title
                       :category (string-trim category)
                       :answers (mapcar #'string-trim answers)
                       :correct (string-to-number correct)
                       :image (unless (equal image "nil") image)
                       :id id)
                      questions))))))
        (nreverse questions)))))

(defun quizy--categories ()
  "Return sorted categories from the current question list."
  (delete-dups
   (sort (mapcar #'quizy-question-category quizy--questions) #'string<)))

(defun quizy--category-options ()
  "Return category completion candidates with question counts and highlights."
  (let* ((counts
          (mapcar
           (lambda (category)
             (cons category
                   (cl-count category quizy--questions
                             :key #'quizy-question-category
                             :test #'equal)))
           (quizy--categories)))
         (values (mapcar #'cdr counts))
         (most (apply #'max values))
         (least (apply #'min values)))
    (mapcar
     (lambda (entry)
       (let* ((category (car entry))
              (count (cdr entry))
              (most-p (= count most))
              (least-p (= count least))
              (marker
               (cond
                ((and most-p least-p) " [БОЛЬШЕ ВСЕГО / МЕНЬШЕ ВСЕГО]")
                (most-p " [БОЛЬШЕ ВСЕГО]")
                (least-p " [МЕНЬШЕ ВСЕГО]")
                (t "")))
              (face (cond
                     ((and most-p least-p) 'highlight)
                     (most-p 'quizy-most-questions-face)
                     (least-p 'quizy-least-questions-face)))
              (label (format "%s — вопросов: %d%s"
                             category count marker)))
         (cons (propertize label 'face face) category)))
     counts)))

(defun quizy--read-category ()
  "Prompt for a category or random questions."
  (let* ((options (quizy--category-options))
         (selection
          (completing-read "Категория: "
                           (cons quizy--random-category
                                 (mapcar #'car options))
                           nil t nil nil quizy--random-category))
         (option (assoc-string selection options)))
    (if option (cdr option) selection)))

(defun quizy--image-path (image)
  "Resolve IMAGE relative to the repository containing the database."
  (when (and image quizy--database-file)
    (let* ((database-directory
            (file-name-directory (expand-file-name quizy--database-file)))
           (repository-root
            (or (locate-dominating-file database-directory "images")
                database-directory)))
      (expand-file-name image repository-root))))

(defun quizy--shuffle (sequence)
  "Return a shuffled list containing the elements of SEQUENCE."
  (let ((items (vconcat sequence)))
    (cl-loop for index downfrom (1- (length items)) above 0
             for other = (random (1+ index))
             for value = (aref items index)
             do (aset items index (aref items other))
             (aset items other value))
    (append items nil)))

(defun quizy--render-answer (number answer)
  "Render answer NUMBER and ANSWER as a selectable widget."
  (let* ((selected quizy--selected-answer)
         (is-correct (= number quizy--current-correct))
         (face (when selected
                 (cond
                  (is-correct 'quizy-correct-face)
                  ((= number selected) 'quizy-incorrect-face))))
         (suffix (cond
                  ((and selected is-correct) " [верный ответ]")
                  ((and selected (= number selected)) " [ваш выбор]")
                  (t "")))
         (begin (point)))
    (widget-create
     'push-button
     :tag (format "%d. %s%s" number answer suffix)
     :button-face (or face 'widget-button)
     :notify (lambda (_widget &optional _event)
               (quizy-answer number)))
    (when face
      (put-text-property begin (point) 'face face))
    (widget-insert "\n")
    nil))

(defun quizy--render-completion ()
  "Render completion feedback after every question in the deck was answered."
  (let ((inhibit-read-only t)
        (category (if (equal quizy--category quizy--random-category)
                      "всех категорий"
                    (format "категории «%s»" quizy--category))))
    (erase-buffer)
    (insert (propertize "Quizy\n" 'face '(:height 1.5 :weight bold)))
    (insert
     (propertize
      (format "Вы ответили на все %d вопросов %s."
              quizy--question-total category)
      'face 'quizy-correct-face))
    (insert "\n\n[c] Выбрать категорию   [q] Выход\n")
    (goto-char (point-min))))

(defun quizy--render ()
  "Render the current question and its answer controls."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "Quizy\n" 'face '(:height 1.5 :weight bold)))
    (insert
     (format "Категория: %s — вопрос %d из %d\n\n"
             (if (equal quizy--category quizy--random-category)
                 quizy--random-category
               quizy--category)
             quizy--question-number quizy--question-total))
    (insert (propertize (quizy-question-title quizy--current-question)
                        'face '(:height 1.3 :weight bold)))
    (insert "\n\n")
    (let* ((image (quizy-question-image quizy--current-question))
           (image-path (quizy--image-path image)))
      (when (and image-path (file-readable-p image-path))
        (if (display-images-p)
            (progn
              (insert-image (create-image image-path))
              (insert "\n\n"))
          (insert (format "[Изображение: %s]\n\n" image)))))
    (dotimes (index 4)
      (quizy--render-answer (1+ index)
                            (nth index quizy--current-answers)))
    (when quizy--selected-answer
      (let* ((correct quizy--current-correct)
             (right (= quizy--selected-answer correct)))
        (insert "\n")
        (insert
         (propertize
          (if right
              "Правильно!"
            (format "Неверно. Правильный ответ: %d. %s"
                    correct
                    (nth (1- correct) quizy--current-answers)))
          'face (if right 'quizy-correct-face 'quizy-incorrect-face)))))
    (insert "\n\n[n] Следующий вопрос   [c] Категория   [q] Выход\n")
    (widget-setup)
    (goto-char (point-min))))

(defun quizy--choose-question ()
  "Choose the next question from a shuffled deck for the selected category."
  (let* ((pool (if (equal quizy--category quizy--random-category)
                   quizy--questions
                 (seq-filter
                  (lambda (question)
                    (equal quizy--category
                           (quizy-question-category question)))
                  quizy--questions))))
    (unless pool
      (user-error "No questions found for category: %s" quizy--category))
    (when (eq quizy--question-deck quizy--uninitialized-deck)
      (setq quizy--question-deck (quizy--shuffle pool)
            quizy--question-total (length pool)
            quizy--question-number 0))
    (if (null quizy--question-deck)
        (setq quizy--current-question nil
              quizy--selected-answer nil)
      (let* ((question (pop quizy--question-deck))
             (answer-order (quizy--shuffle '(1 2 3 4))))
        (setq quizy--current-question question
              quizy--current-answers
              (mapcar (lambda (number)
                        (nth (1- number) (quizy-question-answers question)))
                      answer-order)
              quizy--current-correct
              (1+ (cl-position (quizy-question-correct question)
                               answer-order))
              quizy--selected-answer nil
              quizy--question-number (1+ quizy--question-number))))
    (if quizy--current-question
        (quizy--render)
      (quizy--render-completion))))

(defun quizy-next-question ()
  "Show another random question in the current category."
  (interactive)
  (unless quizy--questions
    (user-error "Start a quiz with M-x quizy first"))
  (when (null quizy--current-question)
    (user-error "All questions in this quiz have been answered"))
  (quizy--choose-question))

(defun quizy-select-category ()
  "Choose a category or switch back to random questions."
  (interactive)
  (unless quizy--questions
    (user-error "Start a quiz with M-x quizy first"))
  (setq quizy--category (quizy--read-category)
        quizy--question-deck quizy--uninitialized-deck)
  (quizy--choose-question))

(defun quizy-answer (number)
  "Select answer NUMBER and show whether it is correct."
  (interactive "nОтвет (1-4): ")
  (unless (and quizy--current-question (memq number '(1 2 3 4)))
    (user-error "Choose an answer from 1 to 4"))
  (unless quizy--selected-answer
    (setq quizy--selected-answer number)
    (quizy--render)))

(defun quizy-answer-1 ()
  "Select answer 1."
  (interactive)
  (quizy-answer 1))

(defun quizy-answer-2 ()
  "Select answer 2."
  (interactive)
  (quizy-answer 2))

(defun quizy-answer-3 ()
  "Select answer 3."
  (interactive)
  (quizy-answer 3))

(defun quizy-answer-4 ()
  "Select answer 4."
  (interactive)
  (quizy-answer 4))

(define-derived-mode quizy-mode special-mode "Quizy"
  "Major mode for answering questions from the Quizy Org database."
  (define-key quizy-mode-map (kbd "1") #'quizy-answer-1)
  (define-key quizy-mode-map (kbd "2") #'quizy-answer-2)
  (define-key quizy-mode-map (kbd "3") #'quizy-answer-3)
  (define-key quizy-mode-map (kbd "4") #'quizy-answer-4)
  (define-key quizy-mode-map (kbd "n") #'quizy-next-question)
  (define-key quizy-mode-map (kbd "c") #'quizy-select-category)
  (define-key quizy-mode-map (kbd "q") #'quit-window))

;;;###autoload
(defun quizy ()
  "Start a random quiz from `quizy-database-file'."
  (interactive)
  (let ((questions (quizy-load-database)))
    (unless questions
      (user-error "No questions found in %s" quizy-database-file))
    (let ((buffer (get-buffer-create "*Quizy*")))
      (with-current-buffer buffer
        (quizy-mode)
        (setq quizy--questions questions
              quizy--database-file (expand-file-name quizy-database-file)
              quizy--category (quizy--read-category)
              quizy--question-deck quizy--uninitialized-deck)
        (quizy--choose-question))
      (pop-to-buffer buffer))))

(provide 'quizy)

;;; quizy.el ends here
