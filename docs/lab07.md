---
sidebar_position: 1
---

# Лабораторна робота 7

## Про роботу

Тема: **"Обробка рядків та файлів мовами функціонального програмування"**.

Виконала: студентка групи **ІПЗ-44мс, Шевченко Влада**.

**Варіант 11**.

## Мета роботи

Опанувати теоретичні основи обробки рядків та текстових файлів мовами функціонального програмування та розробити програми їх реалізації

## Завдання 11.1

Записати в текстовий файл **n рядків тексту**, що задаються програмою на функціональній мові програмування. 
Зчитати рядки із створеного програмою файлу, вивести їх на екран. 
Видалити в початковому тексті з кожного слова його закінчення відповідно до заданого словника.
Словник закінчень представляти **списком** рядків.
Записати в новий текстовий файл результат обробки тексту

### HIPO діаграма

![HIPO діаграма](/labs/lab07/task01_diagram.png)

### Код

```scheme
;; read-console-line: читає один рядок тексту з клавіатури
;; Повертає: рядок (string)
(define (read-console-line)
  (let loop ((chars '()))
    (let ((c (read-char (current-input-port))))
      (cond
        ((eof-object? c) (list->string (reverse chars)))
        ((char=? c #\newline) (list->string (reverse chars)))
        (else (loop (cons c chars)))))))

;; get-user-text-input: отримує декілька рядків тексту від користувача
;; Повертає: список рядків (list of strings)
(define (get-user-text-input)
  (display "Введіть рядки тексту (закінчіть '***')\n")
  (let loop ((lines '()))
    (display "> ") (flush-output)
    (let ((line (read-console-line)))
      (if (string=? line "***")
          (reverse lines)
          (loop (cons line lines))))))

;; -----------------------------------------------------
;; read-endings-from-file: читає всі слова (буквені послідовності) з файлу
;; Параметри:filename - рядок (string), ім'я файлу, з якого читаємо закінчення
;; Повертає: список рядків (list of strings), кожен елемент — слово з файлу
(define (read-endings-from-file filename)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((c (read-char port))
                 (current '())
                 (words '()))
        (cond
          ((eof-object? c)
           (reverse
            (if (null? current)
                words
                (cons (list->string (reverse current)) words))))
          ((char-alphabetic? c)
           (loop (read-char port) (cons c current) words))
          (else
           (if (null? current)
               (loop (read-char port) '() words)
               (loop (read-char port) '()
                     (cons (list->string (reverse current)) words)))))))))

;; -----------------------------------------------------
;; write-lines-to-file: записує список рядків у файл
;; Параметри: filename - ім'я файлу (string)
;;            lines - список рядків (list of strings)
(define (write-lines-to-file filename lines)
  (let ((port (open-output-file filename #:exists 'truncate)))
    (for-each (lambda (line)
                (write line port)
                (newline port))
              lines)
    (close-output-port port)))

;; print-file-contents: друкує вміст файлу на екран
;; Параметри: filename - ім'я файлу (string)
(define (print-file-contents filename)
  (let ((port (open-input-file filename)))
    (let loop ()
      (let ((line (read port)))
        (if (eof-object? line)
            (close-input-port port)
            (begin
              (display line) (newline)
              (loop)))))))

;; -----------------------------------------------------
;; remove-word-ending: видаляє закінчення зі слова, якщо воно підходить
;; Параметри: word - рядок
;;            endings - список закінчень
;; Повертає: новий рядок без закінчення
(define (remove-word-ending word endings)
  (let loop ((ends endings))
    (if (null? ends)
        word
        (let ((suf (car ends)))
          (if (and (> (string-length word) (string-length suf))
                   (string=? (substring word
                                        (- (string-length word) (string-length suf))
                                        (string-length word))
                             suf))
              (substring word 0 (- (string-length word) (string-length suf)))
              (loop (cdr ends)))))))

;; process-text-line: обробляє рядок тексту, видаляючи закінчення
;; Параметри: line - рядок
;;            endings - список закінчень
;; Повертає: оброблений рядок
(define (process-text-line line endings)
  (let ((chars (string->list line)))
    (let loop ((cs chars) (current '()) (acc '()))
      (cond
        ((null? cs)
         (let ((word (if (null? current) '()
                         (string->list (remove-word-ending (list->string current) endings)))))
           (list->string (append acc word))))
        ((member (car cs) '(#\space #\, #\.))
         (let ((word (if (null? current) '()
                         (string->list (remove-word-ending (list->string current) endings)))))
           (loop (cdr cs) '() (append acc word (list (car cs))))))
        (else
         (loop (cdr cs) (append current (list (car cs))) acc))))))

;; обробляє файл, видаляючи закінчення зі слів
;; Параметри: in-name - вхідний файл
;;            out-name - вихідний файл
;;            endings - список закінчень
(define (process-file-with-endings in-name out-name endings)
  (let ((in (open-input-file in-name))
        (out (open-output-file out-name #:exists 'truncate)))
    (let loop ()
      (let ((line (read in)))
        (if (eof-object? line)
            (begin
              (close-input-port in)
              (close-output-port out))
            (begin
              (write (process-text-line line endings) out)
              (newline out)
              (loop)))))))

;; -----------------------------------------------------
(define (main)
  (let* ((source-file "task1_input.txt")
         (output-file "task1_out.txt")
         (endings-file "endings.txt")
         (user-text (get-user-text-input))
         (endings (read-endings-from-file endings-file)))

    (display "\n--- Записаний текст у файл ---\n")
    (write-lines-to-file source-file user-text)
    (print-file-contents source-file)

    (display "\n--- Зчитані закінчення ---\n")
    (display endings) (newline)

    (process-file-with-endings source-file output-file endings)

    (display "\n--- Оброблений текст ---\n")
    (print-file-contents output-file)))

(main)
```

### Скріншот роботи та результату

![Результат роботи](/labs/lab07/task01_result.png)

### Оцінка достовірності результату

Результати є достовірними, оскільки програма виконує поставлені завдання.

### Перевірка коду інструментами штучного інтелекту на відповідність критеріям простоти та Clean code

**Prompt:** Оціни даний код, написаний мовою програмування Scheme. Наскільки він якісний та зрозумілий. Що можна покращити у коді. Код: (код)

### **Model:** GPT

**Відповідь:**  
Оцінюючи ваш код на Scheme, можна сказати наступне:

---

 **Позитивні моменти**

1. **Чітке розділення функцій** – кожна функція виконує конкретну задачу:

   * читання рядка з консолі (`read-console-line`),
   * введення кількох рядків (`get-user-text-input`),
   * робота з файлами (`read-endings-from-file`, `write-lines-to-file`, `print-file-contents`),
   * обробка слів (`remove-word-ending`, `process-text-line`),
   * обробка файлу цілком (`process-file-with-endings`).
2. **Документація** – короткі коментарі перед функціями пояснюють призначення та типи даних.
3. **Рекурсія та функціональний стиль** – дотримано принципи Scheme: немає глобальних змінних, використовується рекурсія та локальні змінні (`let` / `let loop`).

---

 **Моменти, які можна покращити**

1. **Оптимізація `process-text-line`**:

   * Використання `append` у кожній ітерації створює новий список і копіює елементи, що при довгих рядках може знижувати продуктивність.
   * Можна збирати символи у зворотному порядку і потім один раз робити `reverse` на кінці.

2. **Повторне перетворення рядків у списки та назад**:

   * У `remove-word-ending` та `process-text-line` постійно перетворюються рядки у списки символів і назад. Це можна оптимізувати, щоб працювати з рядками напряму, зменшуючи накладні витрати.

3. **Обробка знаків пунктуації**:

   * У `process-text-line` тільки пробіл, кома та крапка розділяють слова. Якщо є інші розділові символи (`!`, `?`, `:` тощо), вони не будуть оброблені.
   * Можна використати `char-whitespace?` та `char-punctuation?` або створити більш гнучку функцію для розділення слів.

4. **Іменування змінних**:

   * Змінні `cs`, `cs`, `current`, `acc` зрозумілі для досвідченого програміста, але можна зробити більш описовими: `chars`, `current-word`, `accumulated-chars`.

5. **Закриття файлів**:

   * У `process-file-with-endings` і `print-file-contents` краще використовувати `call-with-input-file` / `call-with-output-file`, щоб автоматично закривати файли навіть при помилках.

6. **Використання `write` vs `display`**:

   * `write` виводить рядок з лапками, а не чистий текст. Для тексту, який користувач бачить, краще `display` або `fprintf`.

---

 **Додаткові поради**

* Розділити логіку на менші, більш модульні функції для легшого тестування (наприклад, виділення `split-line-into-words`).
* Для роботи з текстом можна використати регулярні вирази або `string-tokenize` (якщо підтримується), щоб спростити обробку слів.
* Можна додати перевірку на існування файлів і обробку помилок для більшої надійності.

---

**Загальна оцінка**

* Код **функціонально робочий і читабельний**, особливо для тих, хто знайомий з Scheme.
* Є **дрібні оптимізації та покращення читабельності**, які зроблять код більш ефективним та менш схильним до помилок.
* Стиль коментування хороший, але деякі локальні змінні можна зробити більш зрозумілими для новачків.


### **Model:** Сlaude

**Відповідь:**  

 Оцінка коду на Scheme

Загальна оцінка
Код написаний грамотно і демонструє хороше розуміння функціонального програмування та роботи з Scheme. Структура логічна, функції добре документовані українською мовою.

 Сильні сторони

1. **Добра документація** - кожна функція має коментар з описом параметрів і результату
2. **Функціональний підхід** - використання рекурсії, immutable структур даних
3. **Читабельність** - осмислені назви функцій українською мовою
4. **Модульність** - функції виконують чітко визначені завдання

 Проблеми та що можна покращити

 1. **Небезпечна робота з файлами**
```scheme
;; Проблема: файл не закривається при помилці
(define (write-lines-to-file filename lines)
  (let ((port (open-output-file filename #:exists 'truncate)))
    (for-each ...) ;; якщо тут виникне помилка, порт залишиться відкритим
    (close-output-port port)))
```

**Рішення**: використовувати `call-with-output-file`:
```scheme
(define (write-lines-to-file filename lines)
  (call-with-output-file filename
    (lambda (port)
      (for-each (lambda (line)
                  (write line port)
                  (newline port))
                lines))
    #:exists 'truncate))
```

 2. **Неефективна конкатенація рядків**
У `process-text-line` використовується `append` на списках символів, що може бути неефективним для довгих текстів:

```scheme
(loop (cdr cs) (append current (list (car cs))) acc)
```

**Краще**:
```scheme
(loop (cdr cs) (cons (car cs) current) acc)
;; потім reverse при необхідності
```

 3. **Відсутність валідації вводу**
```scheme
(define (read-endings-from-file filename)
  (call-with-input-file filename ...))
;; Що якщо файл не існує?
```

**Покращення**:
```scheme
(define (read-endings-from-file filename)
  (if (file-exists? filename)
      (call-with-input-file filename ...)
      (begin
        (display (format "Помилка: файл ~a не знайдено\n" filename))
        '())))
```

 4. **Магічні значення в коді**
```scheme
((member (car cs) '(#\space #\, #\.))
```

Краще винести в константу:
```scheme
(define *word-separators* '(#\space #\, #\.))
```

 5. **Проблема з Unicode**
`char-alphabetic?` може не коректно працювати з українськими літерами в деяких імплементаціях Scheme.

 6. **Відсутність обробки помилок**
Немає `guard` або `with-exception-handler` для обробки можливих помилок вводу-виводу.

 7. **Дублювання логіки**
У `process-file-with-endings` і `print-file-contents` подібна логіка читання файлу - можна винести в окрему функцію:

```scheme
(define (process-file-lines filename proc)
  (call-with-input-file filename
    (lambda (port)
      (let loop ()
        (let ((line (read port)))
          (unless (eof-object? line)
            (proc line)
            (loop)))))))
```

 Приклад покращеної версії основних функцій

```scheme
;; З обробкою помилок
(define (safe-read-endings-from-file filename)
  (guard (ex
          [(file-error? ex)
           (display (format "Помилка читання файлу ~a\n" filename))
           '()])
    (if (file-exists? filename)
        (read-endings-from-file filename)
        (begin
          (display (format "Файл ~a не існує\n" filename))
          '()))))

;; Більш ефективна обробка рядка
(define (process-text-line line endings)
  (define separators '(#\space #\, #\.))
  
  (let loop ((chars (string->list line))
             (current-word '())
             (result '()))
    (cond
      [(null? chars)
       (let ((processed-word 
              (if (null? current-word)
                  '()
                  (string->list (remove-word-ending 
                                 (list->string (reverse current-word)) 
                                 endings)))))
         (list->string (reverse (append processed-word result))))]
      
      [(member (car chars) separators)
       (let ((processed-word 
              (if (null? current-word)
                  '()
                  (string->list (remove-word-ending 
                                 (list->string (reverse current-word)) 
                                 endings)))))
         (loop (cdr chars) 
               '() 
               (cons (car chars) (append processed-word result))))]
      
      [else
       (loop (cdr chars) 
             (cons (car chars) current-word) 
             result)])))
```

 Загальна оцінка: **7.5/10**

Код функціональний і виконує своє завдання, але потребує покращення в обробці помилок, ефективності та захисті від граничних випадків.

## Завдання 11.2

Аналіз унікальності стилю автора. Як результат - авторський “профіль” і оцінка подібності до інших стилів. Опис дій:

1. зчитати кілька текстів різних авторів;

2. для кожного тексту обчислити статистику: 
- середню довжину слова, 
- середню довжину речення, 
- частоту найуживаніших слів, 
- відсоток дієслів,
- відсоток прикметників,
- відсоток сполучників (можна наближено через словники);

3. побудувати “вектор стилю” для кожного автора. Для цього:
- обчислити базові показники: кількість речень,  кількість слів, унікальних слів, 
середня довжина слова (кількість символів), 
середня довжина речення (кількість слів);
- визначити список службових слів;
- здійснити нормалізацію (привести слова до діапазону [0,1]), щоб усі показники були порівнювані за формулою:

![Формула](/labs/lab07/task02_description_01.png)

де s’i -  нормалізоване значення і-го показника;
si - вихідне, необроблене значення і-го показника;
min(si) - мінімальне значення і-го показника серед усіх, які нормалізують;
max(si) - максимальне значення і-го показника серед усіх які нормалізують;

4. для двох авторів (або автора і невідомого тексту) обчислити коефіцієнт подібності, наприклад. косинусної подібності:
![Формула](/labs/lab07/task02_description_02.png)

де A, B - автори або тексти, подібність яких визначається;
||A|| - Евклідова норма (довжина) вектора A, обчислена як корінь квадратний із суми квадратів його компонентів;
AB - скалярний добуток векторів А, В.

5. для невідомого тексту обчислити його вектор і знайти, який з авторів має найменшу відстань (евклідову або косинусну).

### HIPO діаграма

![HIPO діаграма](/labs/lab07/task02_diagram.png)

### Код

```scheme
;; read-lines: читає текстовий файл рядок за рядком
;; Параметри: filename - ім'я файлу (рядок)
;; Повертає: список рядків (strings)
(define (read-lines filename)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((lines '()) (chars '()))
        (let ((c (read-char port)))
          (cond
            ((eof-object? c)
             (if (null? chars)
                 (reverse lines)
                 (reverse (cons (list->string (reverse chars)) lines))))
            ((char=? c #\newline)
             (loop (cons (list->string (reverse chars)) lines) '()))
            (else
             (loop lines (cons c chars)))))))))


;; ------------ Очищення рядків ------------------------------------
;; string-downcase: перетворює всі букви рядка на малі
;; Параметри: str - рядок
;; Повертає: новий рядок з малими літерами
(define (string-downcase str)
  (list->string
   (map (lambda (c)
          (if (char-alphabetic? c)
              (char-downcase c)
              c))
        (string->list str))))

;; filter: залишає у списку лише ті елементи, що задовольняють pred
;; Параметри: pred - предикат, lst - список
;; Повертає: новий список
(define (filter pred lst)
  (cond
    ((null? lst) '())
    ((pred (car lst)) (cons (car lst) (filter pred (cdr lst))))
    (else (filter pred (cdr lst)))))

;; member?: перевіряє, чи є елемент x у списку lst
;; Параметри: x - елемент, lst - список
;; Повертає: #t, якщо є, #f - якщо немає
(define (member? x lst)
  (cond
    ((null? lst) #f)
    ((equal? x (car lst)) #t)
    (else (member? x (cdr lst)))))

;; remove-chars: видаляє всі символи зі списку chars-to-remove
;; Параметри: str - рядок, chars-to-remove - список символів
;; Повертає: новий рядок
(define (remove-chars str chars-to-remove)
  (list->string
   (filter (lambda (c) (not (member? c chars-to-remove)))
           (string->list str))))

;; clean-lines-for-words: очищає рядки для обробки слів
;; Параметри: lines - список рядків
;; Повертає: список очищених рядків (всі букви маленькі, певні символи видалені)
(define (clean-lines-for-words lines)
  (map (lambda (line)
         (string-downcase (remove-chars line (list #\, #\" #\( #\) #\; #\:))))
       lines))

;; split-words: розбиває рядок на список слів (тільки буквені символи)
;; Параметри: str - рядок
;; Повертає: список слів (рядки)
(define (split-words str)
  (let loop ((chars (string->list str))
             (current '())
             (words '()))
    (cond
      ((null? chars)
       (reverse (if (null? current)
                    words
                    (cons (list->string (reverse current)) words))))
      ((not (char-alphabetic? (car chars)))
       (loop (cdr chars) '() (if (null? current) words (cons (list->string (reverse current)) words))))
      (else
       (loop (cdr chars) (cons (car chars) current) words)))))

;; string-join: об'єднує список рядків через роздільник sep
;; Параметри: lst - список рядків, sep - рядок-роздільник
;; Повертає: рядок
(define (string-join lst sep)
  (if (null? lst)
      ""
      (let loop ((lst (cdr lst)) (result (car lst)))
        (if (null? lst)
            result
            (loop (cdr lst) (string-append result sep (car lst)))))))


;; split-sentences: розбиває текст на речення за . ! ?
;; Параметри: text - рядок
;; Повертає: список рядків, кожен рядок - речення
(define (split-sentences text)
  (let loop ((chars (string->list text))
             (current '())
             (sentences '()))
    (cond
      ((null? chars)
       (reverse (if (null? current)
                    sentences
                    (cons (list->string (reverse current)) sentences))))
      ((member? (car chars) (list #\. #\! #\?))
       (loop (cdr chars) '() (cons (list->string (reverse current)) sentences)))
      (else
       (loop (cdr chars) (cons (car chars) current) sentences)))))


;; ------------ Статистика ------------------------------------
;; count-words: кількість слів у списку
;; Параметри: words - список слів
;; Повертає: число
(define (count-words words) (length words))

;; foldl: ліва згортувальна функція
;; Параметри: f - функція (елемент, акумулятор -> новий акумулятор), init - початкове значення, lst - список
;; Повертає: результат згортування
(define (foldl f init lst)
  (if (null? lst)
      init
      (foldl f (f (car lst) init) (cdr lst))))

;; unique-words: список унікальних слів
;; Параметри: words - список слів
;; Повертає: список унікальних слів
(define (unique-words words)
  (define (add-unique word lst)
    (if (member? word lst) lst (cons word lst)))
  (foldl add-unique '() words))

;; avg-word-length: середня довжина слова
;; Параметри: words - список слів
;; Повертає: число
(define (avg-word-length words)
  (if (null? words) 0
      (/ (exact->inexact (apply + (map string-length words)))
         (exact->inexact (length words)))))

;; avg-sentence-length: середня кількість слів у реченні
;; Параметри: sentences - список рядків (речень)
;; Повертає: число
(define (avg-sentence-length sentences)
  (if (null? sentences) 0
      (/ (exact->inexact (apply + (map (lambda (s) (length (split-words s))) sentences)))
         (exact->inexact (length sentences)))))

;; word-frequency: частота слів
;; Параметри: words - список слів
;; Повертає: асоціативний список (word . count)
(define (word-frequency words)
  (define (inc-count word freq)
    (let ((found (assoc word freq)))
      (if found
          (cons (cons word (+ 1 (cdr found)))
                (filter (lambda (x) (not (equal? (car x) word))) freq))
          (cons (cons word 1) freq))))
  (foldl inc-count '() words))

;; count-dictionary: кількість слів зі словника
;; Параметри: words - список слів, dict - список слів словника
;; Повертає: число
(define (count-dictionary words dict)
  (define (count lst)
    (cond
      ((null? lst) 0)
      ((member? (car lst) dict) (+ 1 (count (cdr lst))))
      (else (count (cdr lst)))))
  (count words))

;; dictionary-percentage: відсоток слів зі словника
;; Параметри: words - список слів, dict - список слів словника
;; Повертає: число (0..100)
(define (dictionary-percentage words dict)
  (if (null? words) 0
      (* 100 (/ (exact->inexact (count-dictionary words dict))
                (exact->inexact (length words))))))

;; drop: видаляє перші n елементів списку
;; Параметри: lst - список, n - число
;; Повертає: новий список
(define (drop lst n)
  (if (or (null? lst) (<= n 0))
      lst
      (drop (cdr lst) (- n 1))))

;; take: бере перші n елементів списку
;; Параметри: lst - список, n - число
;; Повертає: новий список
(define (take lst n)
  (if (or (null? lst) (<= n 0))
      '()
      (cons (car lst) (take (cdr lst) (- n 1)))))

;; merge: допоміжна функція для сортування списку
;; Параметри: cmp - функція порівняння, left, right - списки
;; Повертає: відсортований список
(define (merge cmp left right)
  (cond
    ((null? left) right)
    ((null? right) left)
    ((cmp (car left) (car right))
     (cons (car left) (merge cmp (cdr left) right)))
    (else
     (cons (car right) (merge cmp left (cdr right))))))

;; sort: сортування списку за функцією cmp
;; Параметри: lst - список, cmp - функція порівняння
;; Повертає: відсортований список
(define (sort lst cmp)
  (if (or (null? lst) (null? (cdr lst)))
      lst
      (let* ((mid (quotient (length lst) 2))
             (left (take lst mid))
             (right (drop lst mid)))
        (merge cmp (sort left cmp) (sort right cmp)))))

;; display-top-words: виводить n найчастіше вживаних слів
;; Параметри: freq - асоціативний список (word . count), n - число
;; Повертає: нічого, лише виводить
(define (display-top-words freq n)
  (let ((top (take (sort freq (lambda (a b) (> (cdr a) (cdr b)))) n)))
    (let loop ((lst top) (i 1))
      (if (null? lst)
          '()
          (begin
            (display i) (display ". ") (display (car (car lst))) (display ": ") (display (cdr (car lst))) (newline)
            (loop (cdr lst) (+ i 1)))))))

;;--------------------------------------------------
;; normalize: нормалізує список чисел до діапазону [0,1]
;; Параметри: lst - список чисел
;; Повертає: новий список чисел
(define (normalize lst)
  (let* ((min-val (apply min lst))
         (max-val (apply max lst)))
    (if (= (- max-val min-val) 0)
        (map (lambda (x) 0.0) lst)
        (map (lambda (x) (/ (- x min-val) (- max-val min-val))) lst)))) ; s_i - min(s_i)/ max(s_i) - min(s_i)

;; build-style-vectors: будує вектори стилю авторів
;; Параметри: metrics - список списків показників авторів
;; Повертає: список векторів стилю
(define (build-style-vectors metrics)
  (let* ((cols (apply map list metrics)) ; транспонуємо список списків
         (normalized-cols (map normalize cols))) ; нормалізуємо кожен стовпець у [0,1]
    (apply map list normalized-cols)))

;;--------------------------------------------------
;; print-vector-list: виводить список чисел округлених до сотих
;; Параметри: lst - список чисел
;; Повертає: нічого, лише виводить
(define (print-vector-list lst)
  (display "(")
  (let loop ((xs lst))
    (cond
      ((null? xs) (display ")"))
      (else
       (let* ((val (car xs))
              (rounded (/ (round (* (exact->inexact val) 100.0)) 100.0)))
         (display rounded)
         (if (not (null? (cdr xs)))
             (display " ")
             '()))
       (loop (cdr xs))))))
;;=================================================
;; dot-product: скалярний добуток двох векторів
;; Параметри: v1, v2 - списки чисел
;; Повертає: число
(define (dot-product v1 v2)
  (apply + (map * v1 v2)))

;; vector-norm: евклідова норма вектора
;; Параметри: v - список чисел
;; Повертає: число
(define (vector-norm v)
  (sqrt (apply + (map (lambda (x) (* x x)) v))))

;; cosine-sim: косинусна подібність двох векторів
;; Параметри: v1, v2 - списки чисел
;; Повертає: число від 0 до 1
(define (cosine-sim v1 v2)
  (let ((dot (dot-product v1 v2))
        (normA (vector-norm v1))
        (normB (vector-norm v2)))
    (if (or (= normA 0) (= normB 0))
        0
        (/ dot (* normA normB)))))

;;--------------------------------------------------
(define authors-metrics '())

(define (main)
  (let* (;; --- Зчитування словників ---
         (conjunctions (apply append (map split-words (clean-lines-for-words (read-lines "clean//conjunction.txt")))))
         (functional-parts (apply append (map split-words (clean-lines-for-words (read-lines "clean//functional_parts.txt")))))
         (verbs (apply append (map split-words (clean-lines-for-words (read-lines "custom_words_parts//verbs.txt")))))
         (adjectives (apply append (map split-words (clean-lines-for-words (read-lines "custom_words_parts//adjectives.txt")))))
         
         ;; --- Зчитування файлів авторів ---
         (files '("authors//author1.txt"
                  "authors//author2.txt"
                  "authors//author3.txt"))
         (file-contents-words
           (map (lambda (lines)
                  (apply append (map split-words (clean-lines-for-words lines))))
                (map read-lines files)))
         (file-contents-text
           (map (lambda (lines)
                  (string-join (clean-lines-for-words lines) " "))
                (map read-lines files))))
    
    (display "--------------- Статистики авторів ---------------") (newline)
    (let loop ((words-list file-contents-words)
               (text-list file-contents-text)
               (i 1))
      (if (null? words-list)
          'done
          (let* ((words (car words-list))
                 (text (car text-list))
                 (sentences (split-sentences text))
                 (total-words (count-words words))
                 (unique (length (unique-words words)))
                 (avg-wlen (avg-word-length words))
                 (avg-slen (avg-sentence-length sentences))
                 (freq (word-frequency words))
                 (conj-percent (dictionary-percentage words conjunctions))
                 (func-percent (dictionary-percentage words functional-parts))
                 (verb-percent (dictionary-percentage words verbs))
                 (adj-percent (dictionary-percentage words adjectives)))
        
            (set! authors-metrics
                  (cons (list total-words unique avg-wlen avg-slen conj-percent func-percent verb-percent adj-percent)
                        authors-metrics))
        
            (display (string-append "***** Статистика автора " (number->string i) " *****")) (newline)
            (display "Кількість речень: ") (display (round (exact->inexact (length sentences)))) (newline)
            (display "Кількість слів: ") (display (round (exact->inexact total-words))) (newline)
            (display "Унікальних слів: ") (display (round (exact->inexact unique))) (newline)
            (display "Середня довжина слова: ") (display (/ (round (* avg-wlen 100.0)) 100.0)) (newline)
            (display "Середня довжина речення (в словах): ") (display (/ (round (* avg-slen 100.0)) 100.0)) (newline)
            (display "Відсоток сполучників: ") (display (/ (round (* conj-percent 100.0)) 100.0)) (display "%") (newline)
            (display "Відсоток службових слів: ") (display (/ (round (* func-percent 100.0)) 100.0)) (display "%") (newline)
            (display "Відсоток дієслів: ") (display (/ (round (* verb-percent 100.0)) 100.0)) (display "%") (newline)
            (display "Відсоток прикметників: ") (display (/ (round (* adj-percent 100.0)) 100.0)) (display "%") (newline)(newline)
            (display "Топ 10 слів:") (newline)(display-top-words freq 10)(newline)
        
            (loop (cdr words-list) (cdr text-list) (+ i 1)))))
    
    (display "--------------- Вектори стилю авторів ---------------") (newline)
    (let ((style-vectors (build-style-vectors (reverse authors-metrics))))
      (let ((labels '("Кількість слів"
                      "Унікальні слова"
                      "Середня довжина слова"
                      "Середня довжина речення"
                      "Відсоток сполучників"
                      "Відсоток службових слів"
                      "Відсоток дієслів"
                      "Відсоток прикметників")))
        (let loop-authors ((vecs style-vectors) (i 1))
          (if (null? vecs)
              'done
              (begin
                (display (string-append "Автор " (number->string i) ":")) (newline)
                (let loop ((l labels) (v (car vecs)))
                  (if (null? l)
                      'done
                      (begin
                        (display "  ")
                        (display (car l))
                        (display ": ")
                        (let ((val (car v)))
                          (cond
                            ((rational? val)
                             (display (/ (round (* (exact->inexact val) 100.0)) 100.0)))
                            (else
                             (display (/ (round (* val 100.0)) 100.0)))))
                        (newline)
                        (loop (cdr l) (cdr v)))))
                (newline)
                (loop-authors (cdr vecs) (+ i 1)))))))
    ;; --- Додатковий файл для перевірки подібності ---
    (let* ((unknown-lines (read-lines "authors//author_unknown.txt"))
           (unknown-words (apply append (map split-words (clean-lines-for-words unknown-lines))))
           (unknown-text (string-join (clean-lines-for-words unknown-lines) " "))
           (sentences (split-sentences unknown-text))
           (total-words (count-words unknown-words))
           (unique (length (unique-words unknown-words)))
           (avg-wlen (avg-word-length unknown-words))
           (avg-slen (avg-sentence-length sentences))
           (conj-percent (dictionary-percentage unknown-words conjunctions))
           (func-percent (dictionary-percentage unknown-words functional-parts))
           (verb-percent-unknown (dictionary-percentage unknown-words verbs))
           (adj-percent-unknown (dictionary-percentage unknown-words adjectives))
           (unknown-metrics (list total-words unique avg-wlen avg-slen conj-percent func-percent verb-percent-unknown adj-percent-unknown)))

      ;; нормалізація з авторами
      (let* ((all-metrics (append (reverse authors-metrics) (list unknown-metrics)))
             (all-vectors (build-style-vectors all-metrics))
             (author-vectors (take all-vectors (- (length all-vectors) 1)))
             (unknown-vector (list-ref all-vectors (- (length all-vectors) 1))))

        ;; --- Вивід сирих векторів стилю ---
        (display "--------------- Сирі вектори стилю ---------------") (newline)
        (display "Показники: [Кількість слів, Унікальні слова, Середня довжина слова, Середня довжина речення, % сполучників, % службових, % дієслів, % прикметників]")
        (newline) (newline)

        (let loop-authors ((metrics (reverse authors-metrics)) (i 1))
          (if (null? metrics)
              'done
              (begin
                (display (string-append "Автор " (number->string i) ": "))
                (print-vector-list (car metrics))
                (newline)
                (loop-authors (cdr metrics) (+ i 1)))))

        (display "Невідомий: ")
        (print-vector-list unknown-metrics)
        (newline) (newline)

        (display "--------------- Косинусна подібність ---------------") (newline)
        (let loop ((vecs author-vectors) (i 1) (max-sim -1.0) (best-author 0))
          (if (null? vecs)
              (begin
                (display "\nНевідомий текст найбільш схожий на автора: ")
                (display best-author)
                (newline))
              (let ((sim (cosine-sim (car vecs) unknown-vector)))
                (display (string-append "Подібність невідомого тексту до автора " (number->string i) ": "))
                (display (/ (round (* sim 100.0)) 100.0)) ; округлення
                (newline)
                (if (> sim max-sim)
                    (loop (cdr vecs) (+ i 1) sim i)
                    (loop (cdr vecs) (+ i 1) max-sim best-author)))))
        ))))

(main)
```

### Скріншот роботи та результату

![Результат роботи](/labs/lab07/task02_result.png)

### Оцінка достовірності результату

Результати є достовірними, оскільки програма виконує поставлені завдання.

### Перевірка коду інструментами штучного інтелекту на відповідність критеріям простоти та Clean code

**Prompt:** Оціни даний код, написаний мовою програмування Scheme. Наскільки він якісний та зрозумілий. Що можна покращити у коді. Код: (код)

### **Model:** GPT

**Відповідь:**  

Оцінка цього коду показує, що він досить функціональний і добре структурований, але є кілька аспектів щодо якості, зрозумілості та потенційного покращення. Розберемо детально:

---

 **Сильні сторони**

1. **Коментування**:

   * Кожна функція має короткий опис, параметри та значення, що повертається. Це великий плюс для розуміння коду.

2. **Модульність**:

   * Класичний підхід у стилі Scheme: маленькі функції, кожна робить одну конкретну задачу (наприклад, `split-words`, `clean-lines-for-words`, `unique-words`).

3. **Використання рекурсії та `foldl`**:

   * Стиль програмування в функціональному ключі, що природно для Scheme.

4. **Обробка тексту**:

   * Чистка рядків, поділ на слова і речення, статистика і частотний аналіз — реалізовано акуратно, без зайвих залежностей.

5. **Нормалізація і подібність векторів**:

   * Правильне використання косинусної подібності та нормалізації для побудови стилістичних векторів.

---

**Можливі проблеми і місця для покращення**

1. **Продуктивність**

   * Багато функцій (наприклад, `unique-words` через `foldl` з перевіркою `member?`) мають **квадратичну складність**. Для великих текстів це буде повільно.
     → Можна використати хеш-таблицю або асоціативні списки для збереження унікальних слів.
   * Функція `word-frequency` також використовує `assoc` і `filter` у циклі, що теж має квадратичну складність.

2. **Повторення коду**

   * Обробка округлення чисел відбувається багато разів (`/ (round (* val 100.0)) 100.0`). Можна зробити допоміжну функцію `round2` для повторного використання.

3. **Читання і обробка файлів**

   * `read-lines` і подальше перетворення в слова дублюється для кожного файлу. Можна винести в універсальну функцію `process-file` для зменшення повторів.

4. **Читабельність**

   * Величезні блоки в `main` важко швидко сприймати. Можна розбити на підфункції: наприклад, `compute-author-metrics`, `print-author-stats`, `compute-unknown-similarity`.

5. **Імена змінних**

   * Деякі імена (`freq`, `vecs`, `i`) досить короткі, що зменшує зрозумілість при великому коді. Можна використовувати більш описові (`word-freq`, `style-vectors`).

6. **Використання глобальних змінних**

   * `authors-metrics` змінюється через `set!`, що не зовсім функціонально. Краще повертати нові значення з функцій і передавати явно.

7. **Обробка EOF**

   * У `read-lines` використано `list->string` та рекурсію, але можна спростити, використовуючи стандартні функції Scheme для читання рядків (`read-line`) замість побудови рядка вручну.

8. **Список символів для видалення**

   * У `remove-chars` і `clean-lines-for-words` фіксований список символів. Можна винести у константу для легшого налаштування.

9. **Сортування**

   * Реалізація `sort` через merge-sort працює, але Scheme зазвичай має вбудовані сортувальні функції (`sort` у R5RS/R6RS), які більш оптимізовані.

---

**Підсумок**

* Код **функціональний і зрозумілий** для тих, хто знайомий із Scheme та обробкою тексту.
* **Проблеми**: продуктивність на великих текстах, повтори коду, довгий `main`, використання глобальної змінної.
* **Покращення**:

  1. Використати хеш-таблиці для частотного аналізу та унікальних слів.
  2. Розбити `main` на менші функції.
  3. Створити допоміжні функції для повторюваних операцій (округлення, обробка файлів).
  4. Використати більш описові імена змінних.
  5. Мінімізувати використання `set!` і глобальних змінних.

### **Model:** Сlaude

**Відповідь:**  

Аналізую ваш код на Scheme. Загалом це досить об'ємна та функціональна програма для стилометричного аналізу текстів.

Сильні сторони

1. **Функціональний підхід** - код написаний у чистому функціональному стилі з рекурсією
2. **Детальні коментарі** - кожна функція має опис параметрів та результату
3. **Модульність** - функції добре розділені за відповідальністю
4. **Практична цінність** - реалізовано корисний алгоритм атрибуції авторства

Що можна покращити

1. **Дублювання стандартних функцій**
Багато функцій вже є в стандартних бібліотеках Scheme:

```scheme
;; Замість власних реалізацій:
(define (filter pred lst) ...) ; є в SRFI-1
(define (foldl f init lst) ...) ; є fold
(define (member? x lst) ...) ; є member
```

2. **Неефективне читання файлів**
`read-lines` будує список посимвольно з реверсами:

```scheme
;; Краще використовувати read-line:
(define (read-lines filename)
  (call-with-input-file filename
    (lambda (port)
      (let loop ((lines '()))
        (let ((line (read-line port)))
          (if (eof-object? line)
              (reverse lines)
              (loop (cons line lines))))))))
```

3. **Неефективне сортування**
Merge sort з `length` на кожному рівні має складність O(n² log n):

```scheme
;; length викликається багато разів:
(let* ((mid (quotient (length lst) 2))
```

Краще передавати довжину як параметр або використовувати вбудоване `sort`.

4. **Глобальний стан**
```scheme
(define authors-metrics '())
(set! authors-metrics ...) ; мутація глобальної змінної
```

Краще повертати результат з функції та передавати далі.

5. **Складність функції `main`**
Функція `main` надто довга (100+ рядків). Варто розбити на окремі функції:

```scheme
(define (analyze-author filename dictionaries)
  ...)

(define (compare-with-unknown author-vectors unknown-file dictionaries)
  ...)

(define (main)
  (let ((dictionaries (load-dictionaries)))
    (let ((author-data (map (lambda (f) (analyze-author f dictionaries))
                            author-files)))
      (compare-with-unknown author-data "unknown.txt" dictionaries))))
```

6. **Хардкодені шляхи до файлів**
```scheme
(files '("authors//author1.txt" ...))
```

Краще передавати як параметри або читати з конфігурації.

7. **Форматування виводу**
Багато повторюваного коду для виводу:

```scheme
;; Краще створити функцію:
(define (display-stat label value . rest)
  (display label)
  (display ": ")
  (display (round-to-2 value))
  (when (not (null? rest))
    (display (car rest)))
  (newline))

;; Використання:
(display-stat "Кількість слів" total-words)
(display-stat "Відсоток дієслів" verb-percent "%")
```

8. **Обробка помилок**
Код не обробляє можливі помилки (відсутність файлів, порожні списки тощо).

9. **Магічні числа**
```scheme
(display-top-words freq 10) ; чому 10?
(/ (round (* val 100.0)) 100.0) ; повторюється багато разів
```

Варто винести в константи.

10. **Тестування**
Немає юніт-тестів для окремих функцій.

Рефакторинг (приклад)

```scheme
;; Константи
(define *top-words-count* 10)
(define *decimal-places* 2)

;; Утиліти
(define (round-to-decimals n decimals)
  (let ((factor (expt 10 decimals)))
    (/ (round (* n factor)) factor)))

;; Завантаження словників
(define (load-dictionaries)
  (map (lambda (file)
         (apply append 
                (map split-words 
                     (clean-lines-for-words (read-lines file)))))
       '("clean/conjunction.txt"
         "clean/functional_parts.txt"
         "custom_words_parts/verbs.txt"
         "custom_words_parts/adjectives.txt")))

;; Аналіз одного автора
(define (analyze-author-file filename dictionaries)
  (let* ((lines (read-lines filename))
         (words (apply append (map split-words (clean-lines-for-words lines))))
         (text (string-join (clean-lines-for-words lines) " ")))
    (compute-metrics words text dictionaries)))
```

Висновок

**Оцінка: 7/10**

Код функціональний і виконує своє завдання, але потребує рефакторингу для покращення читабельності, ефективності та підтримуваності. Основні проблеми: велика функція `main`, дублювання стандартних функцій, відсутність обробки помилок та глобальний стан.

## Висновок

