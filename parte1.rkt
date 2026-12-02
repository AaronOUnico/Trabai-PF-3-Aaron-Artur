#lang racket
(require rackunit)

;;Cria-se uma estrutura de dados que contém uma palavra
;;e seu número de ocorrências
(struct dicio (palavra contagem) #:transparent)

;;Cria-se uma função que receba uma string grande(Texto)
;;que separa um texto por "palavras"


(define contagens(list (dicio "amor" 1) (dicio "beijo" 2) (dicio "carro" 1)))

;;Função auxiliar que verifica se uma palavra está na lista de contagens atual
(define (atualiza-palavra plava lista)
  (cond
    [(empty? lista)
     (list (dicio plava 1))]
    [(string=? plava (dicio-palavra (first lista)))
     (cons (dicio (dicio-palavra (first lista)) (add1 (dicio-contagem (first lista))))
           (rest lista))]
    [else
     (cons (first lista)
           (atualiza-palavra plava (rest lista)))]))

(define aIecrim(list "alecrim" "alecrim" "dourado" "que" "nasceu" "no" "campo" "sem" "ser" "semeado" "alecrim" "alecrim" "dourado"
"nasceu" "no" "campo" "sem" "ser" "semeado" "foi" "meu" "amor" "que" "me" "disse" "assim" "que" "a" "flor" "do" "campo" "era" "o" "alecrim" "foi"
"meu" "amor" "que" "me" "disse" "assim" "que" "a" "flor" "do" "campo" "era" "o" "alecrim"))


;;Função principal que recebe uma lista de string e uma lista vazia
(define (ctloga-palavra listring lista-dicio)
  (cond
    [(empty? listring)
     lista-dicio]
    [else
     (let([listemp (atualiza-palavra(first listring) lista-dicio)]) 
      (ctloga-palavra (rest listring) listemp))]))