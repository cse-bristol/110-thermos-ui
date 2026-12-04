;; This file is part of THERMOS, copyright © Centre for Sustainable Energy, 2017-2021
;; Licensed under the Reciprocal Public License v1.5. See LICENSE for licensing details.

(ns thermos-backend.spreadsheet.schema-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.java.io :as io]
            [thermos-backend.spreadsheet.schema :as schema]
            [thermos-backend.spreadsheet.core :as ss-core]
            [thermos-backend.spreadsheet.common :as ss-common]
            [thermos-specs.defaults :as defaults]))

(def default-sheet
  "The default document, written to a spreadsheet and read back"
  (let [baos (java.io.ByteArrayOutputStream.)]
    (ss-common/write-to-stream (ss-core/to-spreadsheet defaults/default-document) baos)
    (ss-common/read-to-tables (io/input-stream (.toByteArray baos)))))

(defn- nb-errors [nb]
  (-> (update-in default-sheet [:pipe-costs :rows] #(assoc-in (vec %) [0 :nb] nb))
      (schema/validate-spreadsheet)
      (:import/errors)
      (get-in [:pipe-costs :rows 0 :nb])))

(deftest pipe-sizes-must-be-whole-numbers
  (is (nil? (:import/errors (schema/validate-spreadsheet default-sheet))))
  (is (nil? (nb-errors 20)))
  (is (nil? (nb-errors 20.0)) "excel gives whole numbers as doubles")
  (is (= ["should be a whole number of mm"] (nb-errors 20.1))))
