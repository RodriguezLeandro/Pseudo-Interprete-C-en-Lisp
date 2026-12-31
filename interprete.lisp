(defpackage :pseudo-c
  (:use :cl)
  (:export :run))
(in-package :pseudo-c)

;; Representación histórica de expresiones infijas y memoria por listas.
(defun poner_en_memoria (variables memoria)
	(if (null variables)
		memoria
		(if (eq (cadr variables) '=)
			(poner_en_memoria (cdddr variables) (append (cons (car variables) (cons (cadr variables) (cons (caddr variables) nil ) ) ) memoria)	)
			(poner_en_memoria (cdr variables) (append (list (car variables)) memoria))
		)
	)
)

(defun run (programa entrada &optional (memoria nil))
	(if (null programa)
		'Programa_Vacio
		(if (eq (caar programa) 'int)
			(run (cdr programa) entrada (poner_en_memoria (cdar programa) memoria))
			(if (eq (caar programa) 'main)
				(ejecutar (cadar programa) entrada memoria)
				'No_Hay_Main
			)
		)
	)
)

(defun modificar_var_en_memoria (numero variable memoria &optional (memoria_nueva nil))
	(if (null memoria)
		memoria_nueva
		(if (eq (cadr memoria) '=)
			(if (eq (car memoria) variable)
				(modificar_var_en_memoria numero variable (cdddr memoria) (append memoria_nueva (cons (car memoria) (cons (cadr memoria) (cons numero nil) ) ) ) )
				(modificar_var_en_memoria numero variable (cdddr memoria) (append memoria_nueva	(cons (car memoria) (cons (cadr memoria) (cons (caddr memoria) nil)))))
			)
			(if (eq (car memoria) variable)
				(modificar_var_en_memoria numero variable (cdr memoria) (append memoria_nueva (cons (car memoria) (cons '= (cons numero nil)))))
				(modificar_var_en_memoria numero variable (cdr memoria) (append memoria_nueva (list (car memoria))) )
			)
		)
	)
)

(defun valores_en_memoria (expresion memoria &optional (expresion_numerica nil))
	(if (null expresion)
		expresion_numerica
		(if (numberp (car expresion))
			(valores_en_memoria (cdr expresion) memoria (append expresion_numerica (list (car expresion))))
			(if (pertenece (car expresion) '(+ - * / % > < >= <= == !=) )
				(valores_en_memoria (cdr expresion) memoria (append expresion_numerica (list (car expresion)) )	)
				(valores_en_memoria (cdr expresion) memoria (append expresion_numerica (list (obtener_valor (car expresion) memoria))))
			)
		)
	)
)

(defun obtener_valor (atomo memoria)
	(if (null memoria)
		nil
		(if (eq (cadr memoria) '=)
			(if (eq (car memoria) atomo)
				(caddr memoria)
				(obtener_valor atomo (cdddr memoria))
			)
			(if (eq (car memoria) atomo)
				nil
				(obtener_valor atomo (cdr memoria))
			)
		)
	)
)

(defun conseguir_valor (expresion memoria)
	(if (eq expresion nil)
		nil
		(if (tiene_comparacion expresion)
			(realizar_operaciones_comparacion (conversion_exp_a_b(valores_en_memoria expresion memoria)))
			(if (pertenece (cadr expresion) '(+ - * / %))
				(realizar_operaciones (valores_en_memoria expresion memoria))
				(if (eq (cadr expresion) nil)
					(car (valores_en_memoria expresion memoria))
						(if (eq (cadr expresion) '=)
							(conseguir_valor (cddr expresion) memoria)
							'No_Se_Deberia_Llegar_Nunca_Hasta_Aca
						)
				)
			)
		)
	)
)

(defun tiene_comparacion (lista)
	(if (null lista)
		nil
		(if (pertenece (car lista) '(< > <= >= != ==))
			T
			(tiene_comparacion (cdr lista))
		)
	)
)

(defun conversion_exp_a_b (lista)
	(list (realizar_operaciones (obtener_valor_a lista)) (obtener_operador_comparacion lista) (realizar_operaciones (obtener_valor_b lista)))
)

(defun obtener_valor_a (lista &optional (lista_auxiliar nil))
	(if (null lista)
		lista_auxiliar
		(if (pertenece (car lista) '(> < != == >= <=))
			(obtener_valor_a nil lista_auxiliar)
			(obtener_valor_a (cdr lista) (append lista_auxiliar (list (car lista))))
		)
	)
)

(defun obtener_operador_comparacion (lista)
	(if (null lista)
		nil
		(if (eq (car lista) '>)
			'>
			(if (eq (car lista) '<)
				'<
				(if (eq (car lista) '<=)
					'<=
					(if (eq (car lista) '>=)
						'>=
						(if (eq (car lista) '!=)
							'!
							(if (eq (car lista) '==)
								'==
								(obtener_operador_comparacion (cdr lista))
							)
						)
					)
				)
			)
		)
	)
)

(defun obtener_valor_b (lista &optional (lista_auxiliar nil) (bol 0))
	(if (null lista)
		lista_auxiliar
		(if (eq bol 0)
			(if (pertenece (car lista) '(> < != == >= <=))
				(obtener_valor_b (cdr lista) lista_auxiliar 1)
				(obtener_valor_b (cdr lista) lista_auxiliar 0)
			)
			(obtener_valor_b (cdr lista) (append lista_auxiliar (list (car lista))) 1)
		)
	)
)

(defun realizar_operaciones_comparacion (expresion)
	(if (eq (cadr expresion) '<)
		(if (< (car expresion) (caddr expresion))
			0
			nil
		)
		(if (eq (cadr expresion) '>)
			(if (> (car expresion) (caddr expresion))
				0
				nil
			)
			(if (eq (cadr expresion) '>=)
				(if (>= (car expresion) (caddr expresion))
					0
					nil
				)
				(if (eq (cadr expresion) '<=)
					(if (<= (car expresion) (caddr expresion))
						0
						nil
					)
					(if (eq (cadr expresion) '==)
						(if (eql (car expresion) (caddr expresion))
							0
							nil
						)
						(if (eq (cadr expresion) '!=)
							(if (eql (car expresion) (caddr expresion))
								nil
								0
							)
							'No_Se_Deberia_Llegar_Nunca_Hasta_Aca
						)
					)
				)
			)
		)
	)
)

(defun realizar_operaciones (lista &optional (lista_auxiliar nil))
	(if (null lista)
		lista_auxiliar
		(if (tiene_multiplicacion lista)
			(realizar_operaciones (multiplicar lista))
			(if (tiene_division lista)
				(realizar_operaciones (dividir lista))
				(if (tiene_porcentaje lista)
					(realizar_operaciones (porcentaje lista))
					(if (tiene_suma lista)
						(realizar_operaciones (suma lista))
						(if (tiene_resta lista)
							(realizar_operaciones (resta lista))
							(car lista)
						)
					)
				)
			)
		)
	)
)

(defun tiene_multiplicacion (lista)
	(if (null lista)
		nil
		(if (eq (cadr lista) nil)
			nil
			(if (eq (cadr lista) '*)
				T
				(tiene_multiplicacion (cddr lista))
			)
		)
	)
)

(defun tiene_division (lista)
	(if (null lista)
		nil
		(if (eq (cadr lista) nil)
			nil
			(if (eq (cadr lista) '/)
				T
				(tiene_division (cddr lista))
			)
		)
	)
)

(defun tiene_porcentaje (lista)
	(if (null lista)
		nil
		(if (eq (cadr lista) nil)
			nil
			(if (eq (cadr lista) '%)
				T
				(tiene_porcentaje (cddr lista))
			)
		)
	)
)

(defun tiene_suma (lista)
	(if (null lista)
		nil
		(if (eq (cadr lista) nil)
			nil
			(if (eq (cadr lista) '+)
				T
				(tiene_suma (cddr lista))
			)
		)
	)
)

(defun tiene_resta (lista)
	(if (null lista)
		nil
		(if (eq (cadr lista) nil)
			nil
			(if (eq (cadr lista) '-)
				T
				(tiene_resta (cddr lista))
			)
		)
	)
)

(defun multiplicar (lista &optional (lista_auxiliar nil))
	(if (null lista)
		lista_auxiliar
		(if (eq (cadr lista) nil)
			(append lista_auxiliar (list (car lista)))
			(if (eq (cadr lista) '*)
				(multiplicar (append (list (* (car lista) (caddr lista))) (cdddr lista)) lista_auxiliar)
				(multiplicar (cddr lista) (append lista_auxiliar (list (car lista) (cadr lista) )) )
			)
		)
	)
)

(defun dividir (lista &optional (lista_auxiliar nil))
	(if (null lista)
		lista_auxiliar
		(if (eq (cadr lista) nil)
			(append lista_auxiliar (list (car lista)))
			(if (eq (cadr lista) '/)
				(dividir (append (list (/ (car lista) (caddr lista))) (cdddr lista)) lista_auxiliar)
				(dividir (cddr lista) (append lista_auxiliar (list (car lista) (cadr lista) )) )
			)
		)
	)
)

(defun porcentaje (lista &optional (lista_auxiliar nil))
	(if (null lista)
		lista_auxiliar
		(if (eq (cadr lista) nil)
			(append lista_auxiliar (list (car lista)))
			(if (eq (cadr lista) '%)
				(porcentaje (append (list (mod (car lista) (caddr lista))) (cdddr lista)) lista_auxiliar)
				(porcentaje (cddr lista) (append lista_auxiliar (list (car lista) (cadr lista) )) )
			)
		)
	)
)

(defun suma (lista &optional (lista_auxiliar nil))
	(if (null lista)
		lista_auxiliar
		(if (eq (cadr lista) nil)
			(append lista_auxiliar (list (car lista)))
			(if (eq (cadr lista) '+)
				(suma (append (list (+ (car lista) (caddr lista))) (cdddr lista)) lista_auxiliar)
				(suma (cddr lista) (append lista_auxiliar (list (car lista) (cadr lista) )) )
			)
		)
	)
)

(defun resta (lista &optional (lista_auxiliar nil))
	(if (null lista)
		lista_auxiliar
		(if (eq (cadr lista) nil)
			(append lista_auxiliar (list (car lista)))
			(if (eq (cadr lista) '-)
				(resta (append (list (- (car lista) (caddr lista))) (cdddr lista)) lista_auxiliar)
				(resta (cddr lista) (append lista_auxiliar (list (car lista) (cadr lista) )) )
			)
		)
	)
)

(defun es_variable (expresion memoria)
	(if (null memoria)
		nil
		(if (eq (cadr memoria) '=)
			(if (eq expresion (car memoria))
				T
				(es_variable expresion (cdddr memoria))
			)
			(if (eq expresion (car memoria))
				T
				(es_variable expresion (cdr memoria))
			)
		)
	)
)

(defun pertenece (operador lista_operadores)
	(if (null lista_operadores)
		nil
		(if (eq operador (car lista_operadores))
			T
			(pertenece operador (cdr lista_operadores))
		)
	)
)

(defun operador_ant_en_posterior (lista_con_operadores &optional (lista_auxiliar_con_operadores nil))
	(if (null lista_con_operadores)
		lista_auxiliar_con_operadores
		(if (or (eq (car lista_con_operadores) '++) (eq (car lista_con_operadores) '--))
			(operador_ant_en_posterior (cddr lista_con_operadores) (append lista_auxiliar_con_operadores (cons (cadr lista_con_operadores) (cons (car lista_con_operadores) nil))) )
			(operador_ant_en_posterior (cdr lista_con_operadores) (append lista_auxiliar_con_operadores (cons (car lista_con_operadores) nil)) )
		)
	)
)

(defun obtener_operador (lista_operador)
	(if (null lista_operador)
		nil
		(if (eq (car lista_operador) '+=)
			'+
			(if (eq (car lista_operador) '-=)
				'-
				(if (eq (car lista_operador) '*=)
					'*
					(if (eq (car lista_operador) '/=)
						'/
						(if (eq (car lista_operador) '%=)
							'%
							(obtener_operador (cdr lista_operador))
						)
					)
				)
			)
		)
	)
)

(defun ejecutar (programa entrada memoria &optional(salida nil))
	(if (null programa)
		salida
		(cond
			((eq (caar programa) 'scanf )  (ejecutar (cdr programa) (cdr entrada) (modificar_var_en_memoria (car entrada) (caadar programa) memoria )salida))
			((eq (caar programa) 'printf )  (ejecutar (cdr programa) entrada memoria (append salida (list (conseguir_valor (cadar programa) memoria))) ))
			((es_variable (caar programa) memoria)
				(if (eq (cadar programa) '=)
					(ejecutar (cdr programa) entrada (modificar_var_en_memoria (conseguir_valor (cddar programa) memoria) (caar programa) memoria) salida)
					(if (pertenece (cadar programa) '(+= -= *= /= %=))
						(ejecutar (cons (list (caar programa) '= (caar programa) (obtener_operador (cdar programa)) (realizar_operaciones(valores_en_memoria(cddar programa) memoria))) (cdr programa)) entrada memoria salida)
						(if (eq (cadar programa) '++)
						(ejecutar (cons (list (caar programa) '= (caar programa) '+ '1) (cdr programa))entrada memoria salida)
						(ejecutar (cons (list (caar programa) '= (caar programa) '- '1) (cdr programa))entrada memoria salida)
						)
					)
				)
			)
			((pertenece (caar programa) '(++ --) )	(ejecutar (cons (operador_ant_en_posterior (car programa)) (cdr programa) ) entrada memoria salida))
			((eq (caar programa) 'if)
				(if (eq (conseguir_valor (cadar programa) memoria)	0)
					(if (eq (caadr programa) 'else)
						(ejecutar (append (caddar programa) (cddr programa)) entrada memoria salida)
						(ejecutar (append (caddar programa) (cdr programa)) entrada memoria salida)
					)
					(if (eq (caadr programa) 'else)
						(ejecutar (append (cadadr programa) (cddr programa)) entrada memoria salida)
						(ejecutar (cddr programa) entrada memoria salida)
					)
				)
			)
			((eq (caar programa) 'while)
				(if (eq (conseguir_valor (cadar programa) memoria) 0)
					(ejecutar (append (caddar programa) programa) entrada memoria salida)
					(ejecutar (cdr programa) entrada memoria salida)
				)
			)
		)
	)
)
