((scheme-mode
  .
  ((eval . (progn
			 (dolist (s '(dotimes interval-loop spawn-subtask when-let if-let
								  loop-until spawn-task enmtype-case
								  enmtype-complete-case
								  window-mode-case window-mode-complete-case
								  particletype-complete-case miscent-case
								  scaling-mode-complete-case))
			   (put s 'scheme-indent-function 1))
			 (dolist (s '(cbshoot fbshoot interval-loop-while interval-loop-until))
			   (put s 'scheme-indent-function 2)))))))
