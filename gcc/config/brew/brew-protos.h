/* Prototypes for moxie.c functions used in the md file & elsewhere.
   Copyright (C) 2009-2021 Free Software Foundation, Inc.

This file is part of GCC.

GCC is free software; you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation; either version 3, or (at your option)
any later version.

GCC is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with GCC; see the file COPYING3.  If not see
<http://www.gnu.org/licenses/>.  */

extern void  brew_expand_prologue(void);
extern void  brew_expand_epilogue(bool is_sibcall);
extern int   brew_initial_elimination_offset (int, int);
extern const char *brew_emit_cbranch(machine_mode mode, rtx *operands, int insn_len);
extern const char *brew_emit_bcond(machine_mode mode, int condition, bool reverse, rtx *operands);
extern void brew_expand_call(machine_mode mode, rtx *operands);
extern bool brew_soft_float();
extern int brew_branch_cost(bool speed_p, bool predictable_p);
extern rtx brew_dynamic_chain_address(rtx frameaddr);
extern rtx brew_return_addr_rtx(unsigned int count, rtx frame);
extern void brew_profile_hook();
extern rtx brew_eh_return_handler_rtx();
extern rtx brew_eh_return_stackadj_rtx();
extern bool brew_legitimate_tiny_address_p(rtx x);
extern bool brew_legitimate_offset_address_p(rtx x, bool strict_p);
extern void brew_atomic_pre_fence(HOST_WIDE_INT model);
extern void brew_atomic_post_fence(HOST_WIDE_INT model);
extern void brew_expand_subword_cas(rtx bool_out, rtx old_out, rtx mem, rtx expected, rtx desired, HOST_WIDE_INT model);
extern void brew_expand_subword_rmw(rtx old_out, rtx mem, rtx val, enum rtx_code code, HOST_WIDE_INT model);
extern const char *brew_output_masked_rmw(rtx *operands);
extern void brew_expand_shift (enum rtx_code code, rtx *operands);
class rtl_opt_pass;
namespace gcc { class context; }
extern rtl_opt_pass *make_pass_brew_stall_to_branch (gcc::context *);
