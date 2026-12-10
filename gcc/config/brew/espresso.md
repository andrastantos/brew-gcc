;; Pipeline description of the Espresso core, for the instruction scheduler.
;; Copyright (C) 2026 Free Software Foundation, Inc.
;;
;; This file is part of GCC.
;;
;; GCC is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published
;; by the Free Software Foundation; either version 3, or (at your
;; option) any later version.
;;
;; GCC is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public
;; License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GCC; see the file COPYING3.  If not see
;; <http://www.gnu.org/licenses/>.

;; Espresso executes one instruction per cycle, in order, and an
;; instruction can use the result of the one before it: there is no result
;; latency to schedule around.  A load, a store or a multiply holds the
;; execute stage until it is done (DRAM with the bus idle: a 32-bit load 5
;; cycles, an 8- or 16-bit one 4, a 32-bit store 3, an 8- or 16-bit one 2;
;; a multiply 9).  The timing is from anachron/docs/cpu_espresso/
;; instruction_timing.rst, measured on the RTL; the simulator's cycle model
;; (--timing=espresso) reproduces it.  What sets the pace is instruction
;; fetch over the 16-bit bus, which this description can't express: the
;; pass in brew.cc that puts a load, store or multiply next to a taken
;; branch (brew_stall_to_branch) handles the part of it that depends on the
;; order of instructions.  Brew has no other core, so every -mtune uses
;; this description.

(define_automaton "espresso")
(define_cpu_unit "espresso_issue" "espresso")

(define_insn_reservation "espresso_alu" 1
  (eq_attr "type" "alu,shift,branch,jump,call,return,multi")
  "espresso_issue")

(define_insn_reservation "espresso_mult" 9
  (eq_attr "type" "mult")
  "espresso_issue*9")

(define_insn_reservation "espresso_load" 5
  (eq_attr "type" "load")
  "espresso_issue*5")

(define_insn_reservation "espresso_loadn" 4
  (eq_attr "type" "loadn")
  "espresso_issue*4")

(define_insn_reservation "espresso_store" 1
  (eq_attr "type" "store")
  "espresso_issue*3")

(define_insn_reservation "espresso_storen" 1
  (eq_attr "type" "storen")
  "espresso_issue*2")
