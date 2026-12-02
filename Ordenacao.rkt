#lang racket
(require rackunit)

(struct dicio ( palavra contagem) #:transparent)
(struct lista-dividida(esq dir))

(provide formatarArquivo merge-sort ctloga-palavra)
;;Cria-se uma estrutura de dados que contém uma palavra
;;e seu número de ocorrências
(struct dicio ( palavra contagem) #:transparent)

;;Struct auxiliar para ordenação
(struct lista-dividida(esq dir))

;;Fnções auxiliares

(define (divide-lista lista)
  (define (aux lista tamanho)
    (cond
      [(= 0 tamanho) (lista-dividida empty lista)]
      [else
       (let ([resultado (aux (rest lista) (sub1 tamanho))])
         (lista-dividida
          (cons (first lista) (lista-dividida-esq resultado))
          (lista-dividida-dir resultado)))]))
  (aux lista (quotient (length lista) 2)))

(define (merge lista1 lista2)
  (cond
    [(empty? lista1) lista2]
    [(empty? lista2) lista1]

    [(> (dicio-contagem (first lista1))
        (dicio-contagem (first lista2)))
     (cons (first lista1)
           (merge (rest lista1) lista2))]

    [(and (= (dicio-contagem (first lista1))
             (dicio-contagem (first lista2)))
          (string<? (dicio-palavra (first lista1))
                    (dicio-palavra (first lista2))))
     (cons (first lista1)
           (merge (rest lista1) lista2))]

    [else
     (cons (first lista2)
           (merge lista1 (rest lista2)))]))

;; Ordena uma lista usando Merge Sort
(define (merge-sort lista)
  (cond
    [(empty? lista) empty]
    [(empty? (rest lista)) lista]
    [else
     (let ([dividida (divide-lista lista)])
       (merge
        (merge-sort (lista-dividida-esq dividida))
        (merge-sort (lista-dividida-dir dividida))))]
    ))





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

;;Função principal que recebe uma lista de string e uma lista vazia
(define (ctloga-palavra listring lista-dicio)
  (cond
    [(empty? listring)
     lista-dicio]
    [else
     (let([listemp (atualiza-palavra(first listring) lista-dicio)]) 
      (ctloga-palavra (rest listring) listemp))]))

;;Formata o texo de entrada no formato lista de dícios

(define (formatarArquivo listaDicio n)
(cond[(= n 0)""]
     [else (string-append
  (dicio-palavra (first listaDicio))
  " "
  (number->string (dicio-contagem (first listaDicio)))
  "\n"
  (formatarArquivo (rest listaDicio) (sub1 n)))]


  ))

(define (conta-palavras text n)
 (formatarArquivo (
                 (merge-sort(
                             ctloga-palavra (string-split text) '())n))))


