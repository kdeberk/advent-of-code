[2026-2026] ;; present expected outcome as range

acc = acc + -359

[2385-2385] ;; can apply same op to lower and higher end of range

acc = 4769 - acc if acc < 2385

;; we can add this to our range
;; 4769 - 2384 = 2385 and its smaller

[2384-2385]

acc = acc + -1 if acc < 2384

;; neither 2384 or 2385 are smaller than 2384 if you add one, so this condition never applied
[2384-2385]

acc = 4765 - acc if acc < 2382

;; and we construct a new range since both 2380 and 2381 subtracted from 4765 produce a number smaller 2382
;; We must keep the original range since it does not satify the condition

[2380-2381], [2384-2385]

acc = acc + 1 if acc > 2380


;; but that turns it into a single range again
;; The other range does satisfy, so we have to subtract
;;  so 2380-2381 would not trigger the condition
;; Subtracting -1 from the range makes it not hit the requirement

[2380-2384]

acc = 4773 - acc if acc > 2385



acc = 3937 - acc
acc = acc + -8 if acc > 1554
acc = acc + 513
acc = 2109 - acc if acc > 1055
acc = 1538 - acc
acc = acc + 48 if acc < 460
