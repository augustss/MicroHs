/* Copyright 2023,2024,2025,2026 Lennart Augustsson
 * See LICENSE file for full license.
 *
 * Architecture-dispatched assembly evaluator.
 * Always safe to pass to Unix C compilers: expands to an empty object file
 * when WANT_ASM=0, on unsupported architectures, or under non-standard build
 * configurations (see eval_asm_defs.h).
 */
#include "config.h"
#include "eval_asm_defs.h"

#if HAS_ASM
#if defined(__aarch64__)
#include "eval_arm64.S"
#endif
#endif
