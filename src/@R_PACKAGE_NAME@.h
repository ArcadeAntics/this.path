/*
this.path : Get Executing Script's Path
Copyright (C) 2022-2026   Iris Simmons
 */


/*
My C code is stylized much the same as R's C code. See

https://github.com/wch/r-source/blob/trunk/src/main/names.c#L51

Each function must:
  * be called from R by .External2(.)
  * have a name that starts with "do_"
  * return a SEXP
  * have an argument list (SEXP call, SEXP op, SEXP args, SEXP rho)

call is the LANGSXP that called the C code, like .External2(.C_funname, ...)

op is the operator that called the C code, always .External2

args is the argument list provided to .External2(.), including .C_funname

rho is the environment in which .External2(.) was evaluated, useful for
accessing and assigning variables





for R < 3.0.0, .External2 does not exist, so we must use .External
here are the alternate rules. Each function must:
  * be called from R by .External(.)
  * have a name that starts with "do_"
  * return a SEXP
  * have an argument list (SEXP args)

the first element of 'args' is '.NAME', as usual. The next 3 elements must be
the 'call', 'op', and 'rho' that would have been provided if .External2() was
available. for example:

 .External2(.C_sys_path, verbose)

becomes:

 .External(.C_sys_path,
     quote(.External(.C_sys_path, verbose)),
     .External,
     environment(),
     verbose)
 */


#ifndef R_THISPATH_THISPATH_H
#define R_THISPATH_THISPATH_H


#define R_NO_REMAP
#include <Rinternals.h>         /* need definition of SEXP */
#include "devel.h"
#include "backports.h"          /* need definition of do_formals */
#include "rversiondefines.h"    /* need definition of R_version_less_than */


/* aquarootscript.c */


extern SEXP do_aquarootscript do_formals;


/* backports.c */


#if R_version_less_than(3,1,0)
extern SEXP do_anyNA                 do_formals;
extern SEXP do_anyNA_data_frame      do_formals;
extern SEXP do_anyNA_numeric_version do_formals;
extern SEXP do_anyNA_default         do_formals;
#endif


#if R_version_less_than(3,2,0)
extern SEXP do_dir_exists            do_formals;
extern SEXP do_lengths               do_formals;
extern SEXP do_lengths_default       do_formals;
extern SEXP do_isRegisteredNamespace do_formals;
#endif


#if R_version_less_than(3,3,0)
extern SEXP do_strrep     do_formals;
extern SEXP do_startsWith do_formals;
extern SEXP do_endsWith   do_formals;
#endif


#if R_version_less_than(3,5,0)
extern SEXP do_dotslength do_formals;
#endif


#if R_version_less_than(4,1,0)
extern SEXP do_dotselt do_formals;
#endif


/* basename2.c */


extern SEXP do_basename2_windows do_formals;
extern SEXP do_basename2_unix    do_formals;
extern SEXP do_basename2         do_formals;

extern SEXP do_dirname2_windows do_formals;
extern SEXP do_dirname2_unix    do_formals;
extern SEXP do_dirname2         do_formals;


/* encode_string.c */


extern SEXP do_encode_string do_formals;
extern SEXP do_URL_encode    do_formals;
extern SEXP do_URL_decode    do_formals;


/* error.c */


extern SEXP do_ThisPathInAQUAError                      do_formals;
extern SEXP do_ThisPathInZipFileError                   do_formals;
extern SEXP do_ThisPathNotExistsError                   do_formals;
extern SEXP do_ThisPathNotFoundError                    do_formals;
extern SEXP do_ThisPathNotImplementedError              do_formals;
extern SEXP do_ThisPathUnrecognizedConnectionClassError do_formals;
extern SEXP do_ThisPathUnrecognizedMannerError          do_formals;

extern SEXP do_last_condition do_formals;
extern SEXP do_tryCatch2      do_formals;
extern SEXP do_tryCatch3      do_formals;


/* ext.c */


extern SEXP do_splitext_windows do_formals;
extern SEXP do_splitext_unix    do_formals;
extern SEXP do_splitext         do_formals;

extern SEXP do_removeext_windows do_formals;
extern SEXP do_removeext_unix    do_formals;
extern SEXP do_removeext         do_formals;

extern SEXP do_ext_windows do_formals;
extern SEXP do_ext_unix    do_formals;
extern SEXP do_ext         do_formals;

extern SEXP do_extgets_windows do_formals;
extern SEXP do_extgets_unix    do_formals;
extern SEXP do_extgets         do_formals;


/* files.c */


extern SEXP do_is_clipboard_windows do_formals;
extern SEXP do_is_clipboard_unix    do_formals;
extern SEXP do_is_clipboard         do_formals;
extern SEXP do_is_abs_path_windows  do_formals;
extern SEXP do_is_abs_path_unix     do_formals;
extern SEXP do_is_abs_path          do_formals;
extern SEXP do_fixslash             do_formals;
extern SEXP do_fixbackslash         do_formals;
extern SEXP do_file_URL_path        do_formals;
extern SEXP do_as_file_URL          do_formals;


/* get_file_from_closure.c */


extern SEXP do_get_file_from_closure do_formals;


/* ns-hooks.c */


extern SEXP do_mbcslocale   do_formals;
// extern SEXP do_utf8locale   do_formals;
// extern SEXP do_latin1locale do_formals;
extern SEXP do_R_MB_CUR_MAX do_formals;

#if !defined(R_THIS_PATH_DEVEL)
extern SEXP do_get_ptrs do_formals;
#endif

extern SEXP do_onLoad         do_formals;
extern SEXP do_onUnload       do_formals;


/* pathjoin.c */


extern SEXP do_path_join_windows do_formals;
extern SEXP do_path_join_unix    do_formals;
extern SEXP do_path_join        do_formals;


/* pathsplit.c */


extern SEXP do_path_split_windows do_formals;
extern SEXP do_path_split_unix    do_formals;
extern SEXP do_path_split         do_formals;

extern SEXP do_path_split_1_windows do_formals;
extern SEXP do_path_split_1_unix    do_formals;
extern SEXP do_path_split_1         do_formals;

extern SEXP do_path_unsplit_windows do_formals;
extern SEXP do_path_unsplit_unix    do_formals;
extern SEXP do_path_unsplit         do_formals;


/* print.c */


extern SEXP do_PrintValueEnv                 do_formals;
extern SEXP do_print_ThisPathDocumentContext do_formals;


/* progargs.c */


extern SEXP do_asArgs do_formals;


/* promises.c */


extern SEXP do_is_unevaluated_promise do_formals;
extern SEXP do_promise_is_unevaluated do_formals;
extern SEXP do_forcePromise_no_warn   do_formals;
extern SEXP do_is_R_MissingArg        do_formals;


/* rgui_path.c */


extern SEXP do_CharacterMode do_formals;
extern SEXP do_RConsole      do_formals;


/* rprojroot.c */


extern SEXP do_reset_proj do_formals;


/* setsyspath.c */


extern SEXP do_wrap_source           do_formals;
extern SEXP do_set_sys_path          do_formals;
extern SEXP do_unset_sys_path        do_formals;
extern SEXP do_set_env_path          do_formals;
extern SEXP do_set_src_path          do_formals;
extern SEXP do_set_sys_path_function do_formals;


/* shfile.c */


extern SEXP do_init_file do_formals;
extern SEXP do_site_file do_formals;
extern SEXP do_shFILE    do_formals;
extern SEXP do_shINFO    do_formals;


/* splitroot.c */


extern SEXP do_splitroot_windows  do_formals;
extern SEXP do_splitroot_unix     do_formals;
extern SEXP do_splitroot          do_formals;
extern SEXP do_splitdrive_windows do_formals;
extern SEXP do_splitdrive_unix    do_formals;
extern SEXP do_splitdrive         do_formals;


/* startup.c */


extern SEXP do_with_startup_file       do_formals;
extern SEXP do_is_valid_init_file_expr do_formals;
extern SEXP do_set_init_file           do_formals;
extern SEXP do_unset_init_file         do_formals;


/* sys.c */


extern SEXP do_sys_srcref do_formals;
extern SEXP do_sys_whiches do_formals;


/* thispath.c */


extern SEXP do_fixNewlines        do_formals;
extern SEXP do_splitlines         do_formals;
extern SEXP do_remove_trailing_blank_string do_formals;
extern SEXP do_Rgui_path          do_formals;
extern SEXP do_jupyter_path       do_formals;
extern SEXP do_set_jupyter_path   do_formals;
extern SEXP do_set_gui_path       do_formals;
extern SEXP do_custom_gui_toplevel_nframe do_formals;
extern SEXP do_sys_path           do_formals;
extern SEXP do_getframenumber     do_formals;
extern SEXP do_env_path           do_formals;
extern SEXP do_src_path           do_formals;
extern SEXP do_src_LINENO         do_formals;
extern SEXP do_this_path          do_formals;


/* utils.c */


extern SEXP do_istrue        do_formals;
extern SEXP do_isfalse       do_formals;
extern SEXP do_asLogical     do_formals;
extern SEXP do_asInteger     do_formals;
extern SEXP do_asIntegerGE0  do_formals;
extern SEXP do_IS_SCALAR_STR do_formals;
extern SEXP do_AS_SCALAR_STR do_formals;
extern SEXP do_scalar_streql do_formals;
extern SEXP do_tolower_ASCII do_formals;
extern SEXP do_toupper_ASCII do_formals;
extern SEXP do_str_equal_useBytes do_formals;
extern SEXP do_dotsMissing   do_formals;
extern SEXP do_ddmissing     do_formals;


#endif  /* R_THISPATH_THISPATH_H */
