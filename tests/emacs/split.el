;; Splitting strings, and their lengths in characters.
(dolist (a '(("a b  c") ("a,b,,c" ",") ("a,b,,c" "," t) ("abc" "") (" x , y " "," nil "[ ]+") ("" ",") ("" "," t) ("λ-β--" "-") ("--a" "-") ("abc" "" t) ("a  " " +") (" two words ") ("éa" "")))
 (princ (format "%S => %S\n" a (condition-case e (apply 'split-string a) (error e)))))
(princ (length "λλ"))
