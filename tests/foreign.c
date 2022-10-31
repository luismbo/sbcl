/* Compiled and loaded by backtrace.impure.lisp and alien.impure.lisp
 */

/* This software is part of the SBCL system. See the README file for
 * more information.
 *
 * While most of SBCL is derived from the CMU CL system, the test
 * files (like this one) were written from scratch after the fork
 * from CMU CL.
 *
 * This software is in the public domain and is provided with
 * absolutely no warranty. See the COPYING and CREDITS files for
 * more information.
 */

extern int
sbcl_test_invoke_fn2(int (*fn)(int))
{
    return 1 + fn(40);
}

extern int
sbcl_test_invoke_fn(int (*fn)(int))
{
    return 1 + sbcl_test_invoke_fn2(fn);
}
