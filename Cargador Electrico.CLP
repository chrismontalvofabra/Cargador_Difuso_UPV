; CARGADOR DIFUSO
; ---------------

; BATERIA

(deftemplate bateria
	(slot carga-actual-crisp (type FLOAT))
	(slot proximo-viaje-crisp (type FLOAT))

	(slot mom-tipo-carga-crisp (type FLOAT))
	(slot max-tipo-carga-crisp (type FLOAT))
	(slot mom-tiempo-carga-crisp (type FLOAT))
	(slot max-tiempo-carga-crisp (type FLOAT)))



; VARIABLES DIFUSAS

(deftemplate carga-actual 0 100 %
	((vacio (20 1) (30 0))
	(medio (20 0) (40 1) (50 1) (60 0))
	(recomendado (50 0) (60 1) (70 1) (90 0))
	(completo (80 0) (90 1))))

(deftemplate proximo-viaje 0 400 km
	((breve (100 1) (150 0))
	(estandar (100 0) (150 1) (200 1) (300 0))
	(largo (200 0) (300 1))))

(deftemplate tipo-carga 2 20 kW
	((lenta (2 0) (4 1) (8 0))
	(media (6 0) (10 1) (14 1) (16 0))
	(rapida (14 0) (16 1))))

(deftemplate tiempo-carga 10 480 min
	((corta-duracion (10 0) (40 1) (60 0))
	(media-duracion (40 0) (90 1) (120 1) (180 0))
	(larga-duracion (120 0) (240 1))))




; FUNCION FUZZIFY

(deffunction fuzzify (?fztemplate ?value ?delta)
	(bind ?low (get-u-from ?fztemplate))
	(bind ?hi (get-u-to ?fztemplate))
	(if (<= ?value ?low)
	  then
	   (assert-string
	    (format nil "(%s (%g 1.0) (%g 0.0))" ?fztemplate ?low ?delta))
	  else
	   (if (>= ?value ?hi)
	    then
	     (assert-string
	      (format nil "(%s (%g 0.0) (%g 1.0))"
		?fztemplate (- ?hi ?delta) ?hi))
	    else
	     (assert-string
	      (format nil "(%s (%g 0.0) (%g 1.0) (%g 0.0))"
		?fztemplate (max ?low (- ?value ?delta))
		?value (min ?hi (+ ?value ?delta)) ))
	)))




; INICIALIZACION
(deffacts estado-inicial
	(bateria (carga-actual-crisp -1.0) (proximo-viaje-crisp -1.0)))




; INFERENCIA
; Viajes Breves

(defrule viaje-breve-vacio
	(proximo-viaje breve)
	(carga-actual vacio)
	=>
	(assert (tipo-carga media))
	(assert (tiempo-carga extremely media-duracion)))

(defrule viaje-breve-medio
	(proximo-viaje breve)
	(carga-actual medio)
	=>
	(assert (tipo-carga lenta))
	(assert (tiempo-carga somewhat larga-duracion)))

(defrule viaje-breve-recomendado
	(proximo-viaje breve)
	(carga-actual recomendado)
	=>
	(assert (tipo-carga very lenta))
	(assert (tiempo-carga media-duracion)))

(defrule viaje-breve-completo
	(proximo-viaje breve)
	(carga-actual completo)
	=>
	(assert (tipo-carga extremely lenta))
	(assert (tiempo-carga extremely corta-duracion)))

; Viajes Estandar

(defrule viaje-estandar-vacio
	(proximo-viaje estandar)
	(carga-actual vacio)
	=>
	(assert (tipo-carga more-or-less rapida))
	(assert (tiempo-carga larga-duracion)))

(defrule viaje-estandar-medio
	(proximo-viaje estandar)
	(carga-actual medio)
	=>
	(assert (tipo-carga somewhat media))
	(assert (tiempo-carga media-duracion)))

(defrule viaje-estandar-recomendado
	(proximo-viaje estandar)
	(carga-actual recomendado)
	=>
	(assert (tipo-carga very lenta))
	(assert (tiempo-carga media-duracion)))

(defrule viaje-estandar-completo
	(proximo-viaje estandar)
	(carga-actual completo)
	=>
	(assert (tipo-carga extremely lenta))
	(assert (tiempo-carga very corta-duracion)))


; Viajes Largos

(defrule viaje-largo-vacio
	(proximo-viaje largo)
	(carga-actual vacio)
	=>
	(assert (tipo-carga very rapida))
	(assert (tiempo-carga media-duracion)))

(defrule viaje-largo-medio
	(proximo-viaje largo)
	(carga-actual medio)
	=>
	(assert (tipo-carga media))
	(assert (tiempo-carga more-or-less larga-duracion)))

(defrule viaje-largo-recomendado
	(proximo-viaje largo)
	(carga-actual recomendado)
	=>
	(assert (tipo-carga lenta))
	(assert (tiempo-carga corta-duracion)))

(defrule viaje-largo-completo
	(proximo-viaje largo)
	(carga-actual completo)
	=>
	(assert (tipo-carga very lenta))
	(assert (tiempo-carga corta-duracion)))



; LEER CONSOLA
(defrule leerconsola
    
	(initial-fact)
    
	?f <- (bateria (carga-actual-crisp -1.0))
	=>         
    
	(printout t "Introduzca la Carga Actual (0-100%): " crlf) 
    
	(bind ?c (read))
    
	; Fusificar (Singleton)
	(fuzzify carga-actual ?c 0)

    
    
	(printout t "Introduzca el Proximo Viaje (0-400km): " crlf) 
    
	(bind ?v (read))
    
	; Fusificar con Delta 10 (Incertidumbre)
    
	(fuzzify proximo-viaje ?v 10)

    
    
	; GUARDAMOS los INPUTS en Bateria  
	(modify ?f (carga-actual-crisp ?c) (proximo-viaje-crisp ?v))
)




; DEFUSIFICACION Y SALIDA
(defrule defusificar
    	(declare (salience -1))
    	?b <- (bateria)
    	?tp <- (tipo-carga ?)
    	?tm <- (tiempo-carga ?)
    	=>
    	(bind ?mom-tipo (moment-defuzzify ?tp))
    	(bind ?max-tipo (maximum-defuzzify ?tp))
    	(bind ?mom-tiempo (moment-defuzzify ?tm))
	(bind ?max-tiempo (maximum-defuzzify ?tm))
	; Modificar Bateria
   	(modify ?b
	  (mom-tipo-carga-crisp ?mom-tipo)
       	  (max-tipo-carga-crisp ?max-tipo)
          (mom-tiempo-carga-crisp ?mom-tiempo)
          (max-tiempo-carga-crisp ?max-tiempo))
	; Imprimir resultados
	(printout t " " crlf)
	(printout t "MOM -> Tipo de Carga (kW): " ?mom-tipo crlf)
	(printout t "MAX -> Tipo de Carga (kW): " ?max-tipo crlf)
	(printout t "MOM -> Tiempo de Carga (Min): " ?mom-tiempo crlf)
	(printout t "MAX -> Tiempo de Carga (Min): " ?max-tiempo crlf)    
    	(halt))