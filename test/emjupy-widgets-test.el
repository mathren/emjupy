;;; emjupy-widgets-test.el --- Unit tests: emjupy-widgets.el  -*- lexical-binding: t; no-byte-compile: t -*-

;; Copyright (C) 2026 Mathieu Renzo

;; Author: Mathieu Renzo <mrenzo@arizona.edu>
;; Assisted-by: Claude:claude-opus-5.5 and other free-tier LLMs
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Unit tests of emjupy-widgets.el.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emjupy)
(require 'emjupy-test-helpers)


;;;; The undo guard

(ert-deftest emjupy-test-widget-rules-by-shape ()
  "Each kind of widget state is drawn by the rule its shape calls for.
The order of `emjupy-widget-rules' matters, and this pins it down."
  (cl-flet ((state (&rest kv)
              (let ((h (make-hash-table :test 'equal)))
                (while kv (puthash (pop kv) (pop kv) h))
                h)))
    (dolist (case
             `((step   ,(state "_model_name" "IntSliderModel" "value" 3 "min"
                               0 "max" 9 "step" 1))
               (range  ,(state "_model_name" "IntRangeSliderModel" "value"
                               [2 8] "min" 0 "max" 9 "step" 1 "orientation"
                               "horizontal"))
               (bar    ,(state "_model_name" "IntProgressModel" "value" 3
                               "min" 0 "max" 9))
               (number ,(state "_model_name" "IntTextModel" "value" 3))
               (choose ,(state "_model_name" "DropdownModel" "_options_labels"
                               ["a"] "index" 0))
               (choose-several ,(state "_model_name" "SelectMultipleModel"
                                       "_options_labels" ["a"] "index" []))
               (toggle ,(state "_model_name" "CheckboxModel" "value" :false))
               (toggle ,(state "_model_name" "ValidModel" "value" t "readout"
                               "x"))
               (button ,(state "_model_name" "ButtonModel" "button_style" ""))
               (typed  ,(state "_model_name" "TextModel" "value" "x"
                               "continuous_update" t))
               (color  ,(state "_model_name" "ColorPickerModel" "value"
                               "black" "concise" :false))
               (text   ,(state "_model_name" "LabelModel" "value" "x"))
               (date   ,(state "_model_name" "DatePickerModel" "value" :null))
               (list   ,(state "_model_name" "TagsInputModel" "value" ["p"]
                               "allow_duplicates" t))
               (container ,(state "_model_name" "VBoxModel" "children" []))
               (nil    ,(state "_model_name" "FileUploadModel" "value" []
                               "accept" ""))))
      (ert-info ((format "%s" (gethash "_model_name" (cadr case))))
        (should (eq (car (emjupy--widget-rule (cadr case))) (car case)))))))

(ert-deftest emjupy-test-a-row-of-arrow-buttons-and-a-label ()
  "Buttons showing only an icon show it, and an HBox is one line:
arrows to step through figures, and a label saying which."
  (cl-flet ((state (&rest kv)
              (let ((h (make-hash-table :test 'equal)))
                (while kv (puthash (pop kv) (pop kv) h))
                h)))
    (let ((emjupy--widget-models (make-hash-table :test 'equal)))
      (pcase-dolist (`(,id . ,s)
                     `(("prev" . ,(state "_model_name" "ButtonModel"
                                         "button_style" "" "description" ""
                                         "icon" "arrow-left"))
                       ("next" . ,(state "_model_name" "ButtonModel"
                                         "button_style" "" "description" "Next"
                                         "icon" "arrow-right"))
                       ("label" . ,(state "_model_name" "LabelModel"
                                          "value" "1/3  m40"))
                       ("row" . ,(state "_model_name" "HBoxModel" "children"
                                        ["IPY_MODEL_prev" "IPY_MODEL_next"
                                         "IPY_MODEL_label"]))
                       ("out" . ,(state "_model_name" "OutputModel"))
                       ("col" . ,(state "_model_name" "VBoxModel" "children"
                                        ["IPY_MODEL_row" "IPY_MODEL_out"]))))
        (puthash id (cons nil s) emjupy--widget-models))
      (should (equal (emjupy--widget-view "col")
                     "[ ← ] [ → Next ] 1/3  m40\n"))
      ;; each button keeps its own control
      (let ((line (emjupy--widget-view "col")))
        (should (equal (get-text-property 0 'emjupy-widget line) "prev"))
        (should (equal (get-text-property 8 'emjupy-widget line) "next")))
      ;; a row whose child takes two lines is drawn one under the other
      (puthash "label" (cons nil (state "_model_name" "VBoxModel" "children"
                                        ["IPY_MODEL_prev" "IPY_MODEL_next"]))
               emjupy--widget-models)
      (should (equal (emjupy--widget-view "row")
                     "[ ← ]\n[ → Next ]\n[ ← ]\n[ → Next ]\n")))))

(ert-deftest emjupy-test-buffers-go-where-their-paths-say ()
  "Each binary buffer is put into the widget state at its path."
  (let* ((state (json-parse-string "{\"value\": null, \"files\": [{\"content\": null}]}"
                                   :object-type 'hash-table))
         (data (json-parse-string "{\"buffer_paths\": [[\"value\"], [\"files\", 0, \"content\"]]}"
                                  :object-type 'hash-table))
         (a (emjupy-bytes-make "aa")) (b (emjupy-bytes-make "bb")))
    (emjupy--widget-put-buffers state data (list a b))
    (should (eq (gethash "value" state) a))
    (should (eq (gethash "content" (aref (gethash "files" state) 0)) b))))

(ert-deftest emjupy-test-bytes-take-the-image-and-media-rules ()
  "A value of bytes with a format is an image; with autoplay, a sound or video."
  (cl-flet ((state (&rest kv)
              (let ((h (make-hash-table :test 'equal)))
                (while kv (puthash (pop kv) (pop kv) h))
                h)))
    (should (eq (car (emjupy--widget-rule
                      (state "value" (emjupy-bytes-make "x") "format" "png"
                             "width" "")))
                'image))
    (should (eq (car (emjupy--widget-rule
                      (state "value" (emjupy-bytes-make "x") "format" "wav"
                             "autoplay" t)))
                'media))
    (should (eq (car (emjupy--widget-rule
                      (state "value" [] "accept" "" "multiple" :false)))
                'upload))))

(provide 'emjupy-widgets-test)

;;; emjupy-widgets-test.el ends here
