#lang racket
(require rackunit)

;;Cria-se uma estrutura de dados que contém uma palavra
;;e seu número de ocorrências
(struct dicio (palavra contagem) #:transparent)

;;Cria-se uma função que receba uma string grande(Texto)
;;que separa um texto por "palavras"

(define (empty-string? branco)
  (string=? branco ""))


(define (morf-esta? mor dicios)
  (cond
    [(empty-string? mor)
     (verso)]
    [(string=? mor (first dicio-palavra dicios))
     (add1 (first dicio-contagem))]
    [else
     (morf-esta? (rest dicio-palavra dicios))]))
(define (lista-dicio verso)
  (cond
    [(empty-string? (first))]))