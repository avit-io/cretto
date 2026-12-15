;;; cretto-shop.el --- The shop of the book, with its promises  -*- lexical-binding: t; -*-

;;; Commentary:
;; The shop of Cartone's book: a web front, payments behind it, one postgres.  Here it is
;; written again, so that the book of Cretto stands alone, and with the promises it makes.

;;; Code:

(require 'cartone)
(require 'cretto)

(defconst shop-system
  (cartone-box*
   'shop
   :provides '((www http))
   :parts (list (cartone-unit* 'pg :image "postgres:16"
                               :provides '((sql postgres 5432)))
                (cartone-unit* 'web :image "shop/web:1.4" :replicas 3
                               :provides '((http http 8080))
                               :requires '((pay http)))
                (cartone-box* 'payments
                              :requires '((db postgres))
                              :provides '((api http))
                              :parts (list (cartone-unit* 'api :image "pay/api:2.1" :replicas 2
                                                          :provides '((http http 8080))
                                                          :requires '((db postgres)))
                                           (cartone-unit* 'worker :image "pay/worker:2.1"
                                                          :requires '((db postgres))))
                              :wires '(((self db) (api db))
                                       ((self db) (worker db))
                                       ((api http) (self api)))))
   :wires '(((pg sql) (payments db))
            ((payments api) (web pay))
            ((web http) (self www))))
  "The shop: a web front, payments behind it, one postgres.")

(defconst shop-cretto
  (cretto* shop-system
           :measure 'linkerd
           :promises '(((shop) www :ok 99.9 :p99 300)
                       ((shop payments) api :ok 99.95 :p99 200)
                       ((shop pg) sql :ok 99.95 :p99 20 :given t)))
  "What the shop promises.
To the world, through the box; payments, through its box too; the
database is given: who runs it keeps the promise, and Linkerd cannot see it.")

(provide 'cretto-shop)
;;; cretto-shop.el ends here
