/*
this.path : Get Executing Script's Path
Copyright (C) 2023-2024   Iris Simmons
 */


#include "thispathdefn.h"


#define t_or_f(x) ( (x) ? (R_TrueValue) : (R_FalseValue) )


SEXP do_istrue do_formals
{
    do_start_no_call_op_rho("istrue", 1);


    return t_or_f(Rf_asLogical(CAR(args)) == TRUE);
}


SEXP do_isfalse do_formals
{
    do_start_no_call_op_rho("isfalse", 1);


    return t_or_f(Rf_asLogical(CAR(args)) == FALSE);
}


SEXP do_asLogical do_formals
{
    do_start_no_call_op_rho("asLogical", 1);
    return Rf_ScalarLogical(Rf_asLogical(CAR(args)));
}


SEXP do_asInteger do_formals
{
    do_start_no_call_op_rho("asInteger", 1);


    return Rf_ScalarInteger(Rf_asInteger(CAR(args)));
}


SEXP do_asIntegerGE0 do_formals
{
    do_start_no_call_op_rho("asIntegerGE0", 1);


    int value = Rf_asInteger(CAR(args));
    if (value == NA_INTEGER || value < 0)
        Rf_error(_("invalid '%s' value"), "n");
    return Rf_ScalarInteger(value);
}


SEXP do_IS_SCALAR_STR do_formals
{
    do_start_no_call_op_rho("IS_SCALAR_STR", 1);
    SEXP x = CAR(args);
    return t_or_f(IS_SCALAR(x, STRSXP));
}


SEXP do_AS_SCALAR_STR do_formals
{
    do_start_no_call_op_rho("AS_SCALAR_STR", 1);
    return Rf_ScalarString(Rf_asChar(CAR(args)));
}


SEXP do_scalar_streql do_formals
{
    do_start_no_call_op_rho("scalar_streql", 2);
    SEXP e1 = CAR(args); args = CDR(args);
    if (!IS_SCALAR(e1, STRSXP))
        return R_FalseValue;
    SEXP e2 = CAR(args); args = CDR(args);
    // if (IS_SCALAR(e2, LGLSXP) && LOGICAL(e2)[0] == NA_LOGICAL)
    //     e2 = Rf_ScalarString(NA_STRING);
    if (!IS_SCALAR(e2, STRSXP))
        return R_FalseValue;
    e1 = STRING_ELT(e1, 0);
    e2 = STRING_ELT(e2, 0);
    if (e1 == e2)
        return R_TrueValue;
    if (e1 == NA_STRING || e2 == NA_STRING)
        return R_FalseValue;
    return t_or_f(streql(R_CHAR(e1), R_CHAR(e2)));
}


SEXP do_tolower_ASCII do_formals
{
    do_start_no_call_op_rho("tolower_ASCII", 1);


    SEXP x = CAR(args);
    if (TYPEOF(x) != STRSXP)
        Rf_error(_("invalid '%s' argument"), "x");


    R_xlen_t n = XLENGTH(x);
    SEXP value = Rf_allocVector(STRSXP, n);
    Rf_protect(value);
    for (R_xlen_t i = 0; i < n; i++) {
        SEXP cs = STRING_ELT(x, i);
        const char *s = R_CHAR(cs);
        int nchar = (int) strlen(s);
        if (nchar == 0) continue;
        char _buf[nchar + 1];
        char *buf = _buf;
        for (int j = 0; j < nchar; j++) {
            if (s[j] >= 'A' && s[j] <= 'Z')
                *buf = s[j] + 32;
            else
                *buf = s[j];
            buf++;
        }
        *buf = '\0';
        SET_STRING_ELT(value, i, Rf_mkCharLenCE(_buf, nchar, Rf_getCharCE(cs)));
    }
    Rf_unprotect(1);
    return value;
}


SEXP do_toupper_ASCII do_formals
{
    do_start_no_call_op_rho("toupper_ASCII", 1);


    SEXP x = CAR(args);
    if (TYPEOF(x) != STRSXP)
        Rf_error(_("invalid '%s' argument"), "x");


    R_xlen_t n = XLENGTH(x);
    SEXP value = Rf_allocVector(STRSXP, n);
    Rf_protect(value);
    for (R_xlen_t i = 0; i < n; i++) {
        SEXP cs = STRING_ELT(x, i);
        const char *s = R_CHAR(cs);
        int nchar = (int) strlen(s);
        if (nchar == 0) continue;
        char _buf[nchar + 1];
        char *buf = _buf;
        for (int j = 0; j < nchar; j++) {
            if (s[j] >= 'a' && s[j] <= 'z')
                *buf = s[j] - 32;
            else
                *buf = s[j];
            buf++;
        }
        *buf = '\0';
        SET_STRING_ELT(value, i, Rf_mkCharLenCE(_buf, nchar, Rf_getCharCE(cs)));
    }
    Rf_unprotect(1);
    return value;
}


SEXP do_str_equal_useBytes do_formals
{
    do_start_no_call_op_rho("str_equal_useBytes", 2);


    SEXP e1 = CAR(args),
         e2 = CADR(args);
    if (TYPEOF(e1) != STRSXP)
        Rf_error(_("invalid '%s' argument"), "e1");
    if (TYPEOF(e2) != STRSXP)
        Rf_error(_("invalid '%s' argument"), "e2");


    R_xlen_t n1 = XLENGTH(e1),
             n2 = XLENGTH(e2);
    if (n1 == 0 || n2 == 0) return Rf_allocVector(LGLSXP, 0);


    R_xlen_t n = (n1 > n2) ? n1 : n2;
    SEXP value = Rf_allocVector(LGLSXP, n);
    int *lvalue = LOGICAL(value);
    Rf_protect(value);
    for (R_xlen_t i = 0; i < n; i++) {
        const char *s1 = R_CHAR(STRING_ELT(e1, i % n1));
        const char *s2 = R_CHAR(STRING_ELT(e2, i % n2));
        lvalue[i] = (strcmp(s1, s2) == 0);
    }
    Rf_unprotect(1);
    return value;
}


SEXP do_dotsMissing do_formals
{
    do_start_no_call_op("...missing", 0);


    SEXP e = parent_frame(rho);
    if (my_findValInFrame(e, R_DotsSymbol) == my_UnboundValue)
        Rf_error(_("incorrect context: the current call has no '...' to look in"));


    int len;
    {
        SEXP expr = Rf_protect(Rf_lang1(dotsLengthSymbol));
        len = Rf_asInteger(Rf_eval(expr, e));
        Rf_unprotect(1);
    }


    SEXP value = Rf_protect(Rf_allocVector(LGLSXP, len));
    int *lvalue = LOGICAL(value);
    SEXP expr = Rf_protect(Rf_lang2(missingSymbol, R_NilValue));
    char buf[15];
    for (int i = 0; i < len; i++) {
        snprintf(buf, 15, "..%d", i + 1);
        SETCADR(expr, Rf_install(buf));
        lvalue[i] = Rf_asLogical(Rf_eval(expr, e));
    }
    Rf_unprotect(2);
    return value;
}


SEXP do_ddmissing do_formals
{
    do_start_no_op("..missing", 1);


    int i;
    SEXP si = CAR(args);
    if (!Rf_isNumeric(si) || Rf_xlength(si) != 1)
        Rf_errorcall(call, _("indexing '...' with an invalid index"));
    i = Rf_asInteger(si);
    if (i <= 0)
        Rf_error(_("indexing '...' with non-positive index %d"), i);


    SEXP e = parent_frame(rho);
    if (my_findValInFrame(e, R_DotsSymbol) == my_UnboundValue)
        Rf_error(_("incorrect context: the current call has no '...' to look in"));


    SEXP value = Rf_protect(Rf_allocVector(LGLSXP, 1));
    char buf[15];
    snprintf(buf, 15, "..%d", i);
    SEXP expr = Rf_protect(Rf_lang2(missingSymbol, Rf_install(buf)));
    LOGICAL(value)[0] = Rf_asLogical(Rf_eval(expr, e));
    Rf_unprotect(2);
    return value;
}
