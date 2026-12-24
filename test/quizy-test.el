;;; quizy-test.el --- Tests for Quizy -*- lexical-binding: t; -*-

(require 'ert)
(require 'quizy)

(ert-deftest quizy-loads-the-shared-question-database ()
  (let ((questions (quizy-load-database)))
    (should (= (length questions) 1024))
    (should (cl-every
             (lambda (question)
               (and (= (length (quizy-question-answers question)) 4)
                    (memq (quizy-question-correct question) '(1 2 3 4))))
             questions))))

(ert-deftest quizy-includes-the-new-school-category ()
  (let* ((quizy--questions (quizy-load-database))
         (option
          (seq-find
           (lambda (item)
             (equal (cdr item) "Снова в школу"))
           (quizy--category-options))))
    (should (= (cl-count "Снова в школу" quizy--questions
                         :key #'quizy-question-category
                         :test #'equal)
               39))
    (should option)
    (should (string-match-p
             "вопросов: 39"
             (substring-no-properties (car option))))))

(ert-deftest quizy-parses-category-and-answer-properties ()
  (let* ((questions (quizy-load-database))
         (question
          (seq-find
           (lambda (item)
             (equal (quizy-question-title item) "Какого цвета Пакман?"))
           questions)))
    (should question)
    (should (equal (quizy-question-category question) "Гик-культура"))
    (should (equal (quizy-question-correct question) 4))
    (should (equal (length (quizy-question-answers question)) 4))))

(ert-deftest quizy-persists-good-and-bad-question-reports ()
  (let ((file (make-temp-file "quizy-review-" nil ".org"))
        (id "review-test"))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert
             "** Reviewable question\n:PROPERTIES:\n"
             ":ID: review-test\n:CATEGORY: Test\n"
             ":ANSWER1: One\n:ANSWER2: Two\n"
             ":ANSWER3: Three\n:ANSWER4: Four\n"
             ":CORRECT: 2\n:EXTRACTION_QUALITY: needs_agent_review\n"
             ":END:\n"))
          (with-temp-buffer
            (quizy-mode)
            (setq quizy--database-file file
                  quizy--current-question
                  (quizy-question-create
                   :title "Reviewable question" :category "Test"
                   :id id :quality "needs_agent_review"))
            (quizy-report-good-question)
            (should (equal (quizy-question-quality quizy--current-question)
                           "manual"))
            (should (equal (quizy-question-quality
                            (car (quizy-load-database file)))
                           "manual"))
            (quizy-report-bad-question)
            (should (equal (quizy-question-quality quizy--current-question)
                           "needs_human_review"))
            (should (equal (quizy-question-quality
                            (car (quizy-load-database file)))
                           "needs_human_review"))))
      (let ((buffer (get-file-buffer file)))
        (when buffer
          (kill-buffer buffer)))
      (delete-file file))))

(ert-deftest quizy-reports-incorrect-answers-at-category-completion ()
  (let ((question (quizy-question-create
                   :title "Which answer is right?"
                   :category "Test"
                   :answers '("Wrong" "Correct" "Other" "Last")
                   :correct 2
                   :id "summary-test")))
    (with-temp-buffer
      (quizy-mode)
      (setq quizy--current-question question
            quizy--current-answers (quizy-question-answers question)
            quizy--current-correct 2
            quizy--question-total 1
            quizy--category "Test")
      (quizy-answer 1)
      (should (= (length quizy--incorrect-answers) 1))
      (setq quizy--current-question nil)
      (quizy--render-completion)
      (should (string-match-p
               "Which answer is right\\? — Correct"
               (buffer-string)))
      (should-not quizy--incorrect-answers))))

(ert-deftest quizy-image-links-resolve-from-the-shared-repository ()
  (let ((quizy--database-file quizy-database-file)
        (question
         (seq-find #'quizy-question-image (quizy-load-database))))
    (should question)
    (should (file-readable-p
             (quizy--image-path (quizy-question-image question))))))

(ert-deftest quizy-golf-question-has-its-screenshot-image ()
  (let* ((quizy--database-file quizy-database-file)
         (question
          (seq-find
           (lambda (item)
             (equal (quizy-question-title item)
                    "Как называется подставка под мячик для гольфа?"))
           (quizy-load-database))))
    (should question)
    (should (equal (quizy-question-image question)
                   "./images/qimg_real_как-называется-подставка-под-мячик-для-г-83ca2fad.jpg"))
    (should (file-readable-p
             (quizy--image-path (quizy-question-image question))))))

(ert-deftest quizy-golf-strike-question-has-its-screenshot-image ()
  (let* ((quizy--database-file quizy-database-file)
         (question
          (seq-find
           (lambda (item)
             (equal (quizy-question-title item)
                    "Какого удара нет в гольфе?"))
           (quizy-load-database))))
    (should question)
    (should (equal (quizy-question-category question) "Спорт"))
    (should (equal (quizy-question-correct question) 2))
    (should (equal (quizy-question-answers question)
                   '("Питч" "Кросс" "Хук" "Пуш")))
    (should (file-readable-p
             (quizy--image-path (quizy-question-image question))))))

(ert-deftest quizy-category-options-show-counts-and-highlight-extremes ()
  (let* ((quizy--questions
          (list (quizy-question-create :category "Many")
                (quizy-question-create :category "Many")
                (quizy-question-create :category "Many")
                (quizy-question-create :category "Few")))
         (options (quizy--category-options))
         (few (car options))
         (many (cadr options)))
    (should (string-match-p "вопросов: 3 \\[БОЛЬШЕ ВСЕГО\\]"
                            (substring-no-properties (car many))))
    (should (eq (get-text-property 0 'face (car many))
                'quizy-most-questions-face))
    (should (string-match-p "вопросов: 1 \\[МЕНЬШЕ ВСЕГО\\]"
                            (substring-no-properties (car few))))
    (should (eq (get-text-property 0 'face (car few))
                'quizy-least-questions-face))))

(ert-deftest quizy-category-picker-returns-the-category-not-its-label ()
  (let* ((quizy--questions
          (list (quizy-question-create :category "A")
                (quizy-question-create :category "A")
                (quizy-question-create :category "B")))
         (selected-label nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _arguments)
                 (setq selected-label (cadr collection)))))
      (should (equal (quizy--read-category) "A"))
      (should (string-match-p "вопросов: 2"
                              (substring-no-properties selected-label))))))

(ert-deftest quizy-selects-only-questions-in-the-chosen-category ()
  (let ((questions
         (list (quizy-question-create
                :title "One" :category "A" :answers '("1" "2" "3" "4")
                :correct 1 :id "a")
               (quizy-question-create
                :title "Two" :category "B" :answers '("1" "2" "3" "4")
                :correct 1 :id "b"))))
    (with-temp-buffer
      (quizy-mode)
      (setq quizy--questions questions
            quizy--category "B")
      (cl-letf (((symbol-function 'quizy--render) #'ignore))
        (quizy--choose-question))
      (should (equal (quizy-question-category quizy--current-question) "B")))))

(ert-deftest quizy-asks-every-question-once-before-completing-a-category ()
  (let ((questions
         (list (quizy-question-create
                :title "One" :category "A" :answers '("1" "2" "3" "4")
                :correct 1 :id "a")
               (quizy-question-create
                :title "Two" :category "A" :answers '("1" "2" "3" "4")
                :correct 1 :id "b")
               (quizy-question-create
                :title "Three" :category "A" :answers '("1" "2" "3" "4")
                :correct 1 :id "c")
               (quizy-question-create
                :title "Other category" :category "B"
                :answers '("1" "2" "3" "4") :correct 1 :id "d")))
        (completed nil)
        seen)
    (with-temp-buffer
      (quizy-mode)
      (setq quizy--questions questions
            quizy--category "A"
            quizy--question-deck quizy--uninitialized-deck)
      (cl-letf (((symbol-function 'quizy--shuffle)
                 (lambda (sequence)
                   (if (equal sequence '(1 2 3 4))
                       sequence
                     (reverse sequence))))
                ((symbol-function 'quizy--render) #'ignore)
                ((symbol-function 'quizy--render-completion)
                 (lambda () (setq completed t))))
        (quizy--choose-question)
        (while quizy--current-question
          (push (quizy-question-id quizy--current-question) seen)
          (quizy--choose-question)))
      (should (= (length seen) 3))
      (should (= (length (delete-dups seen)) 3))
      (should (= quizy--question-total 3))
      (should (= quizy--question-number 3))
      (should completed)
      (should-not quizy--current-question)
      (should-error (quizy-next-question) :type 'user-error))))

(ert-deftest quizy-shuffles-answers-and-tracks-the-correct-choice ()
  (let ((question (quizy-question-create
                   :title "Test question"
                   :category "Test"
                   :answers '("One" "Two" "Three" "Four")
                   :correct 2
                   :id "test")))
    (with-temp-buffer
      (quizy-mode)
      (setq quizy--questions (list question)
            quizy--category "Test")
      (cl-letf (((symbol-function 'quizy--shuffle)
                 (lambda (sequence)
                   (if (equal sequence '(1 2 3 4))
                       '(4 3 2 1)
                     sequence)))
                ((symbol-function 'quizy--render) #'ignore))
        (quizy--choose-question))
      (should (equal quizy--current-answers
                     '("Four" "Three" "Two" "One")))
      (should (= quizy--current-correct 3))
      (cl-letf (((symbol-function 'quizy--render) #'ignore))
        (quizy-answer 3))
      (should (= quizy--selected-answer quizy--current-correct)))))

(ert-deftest quizy-starts-with-four-selectable-answers ()
  (cl-letf (((symbol-function 'completing-read)
             (lambda (_prompt _collection &optional _predicate _require-match
                      _initial-input _hist default)
               default))
            ((symbol-function 'pop-to-buffer) #'ignore))
    (quizy)
    (with-current-buffer "*Quizy*"
      (should (derived-mode-p 'quizy-mode))
      (should (string-match-p "Категория: Случайный вопрос"
                              (buffer-string)))
      (dolist (number '(1 2 3 4))
        (should (string-match-p (format "\\[%d\\. " number)
                                (buffer-string))))))
  (when (get-buffer "*Quizy*")
    (kill-buffer "*Quizy*")))

(ert-deftest quizy-rejects-incomplete-question-entries ()
  (let ((file (make-temp-file "quizy-invalid-" nil ".org")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "** Broken question\n:PROPERTIES:\n"
                    ":CATEGORY: Test\n:ANSWER1: One\n:CORRECT: 1\n"
                    ":END:\n"))
          (should-error (quizy-load-database file) :type 'user-error))
      (delete-file file))))

(ert-deftest quizy-shows-feedback-and-highlights-answer-buttons ()
  (let ((question (quizy-question-create
                   :title "Test question"
                   :category "Test"
                   :answers '("One" "Two" "Three" "Four")
                   :correct 2
                   :id "test")))
    (with-temp-buffer
      (quizy-mode)
      (setq quizy--questions (list question)
            quizy--database-file quizy-database-file
            quizy--category "Test"
            quizy--current-question question
            quizy--current-answers (quizy-question-answers question)
            quizy--current-correct (quizy-question-correct question))
      (quizy--render)
      (should (string-match-p "1\\. One" (buffer-string)))
      (should (string-match-p "4\\. Four" (buffer-string)))
      (should (string-match-p "Хороший вопрос" (buffer-string)))
      (quizy-answer 1)
      (should (= quizy--selected-answer 1))
      (should (string-match-p "Неверно\\. Правильный ответ: 2\\. Two"
                              (buffer-string)))
      (should (text-property-any (point-min) (point-max) 'face
                                 'quizy-correct-face))
      (should (text-property-any (point-min) (point-max) 'face
                                 'quizy-incorrect-face)))))

(provide 'quizy-test)

;;; quizy-test.el ends here
