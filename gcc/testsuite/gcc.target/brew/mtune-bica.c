/* { dg-do preprocess } */
/* { dg-options "-mtune=bica" } */

#ifndef __BREW_TUNE_BICA__
#error __BREW_TUNE_BICA__ not defined
#endif
#ifdef __BREW_TUNE_ESPRESSO__
#error __BREW_TUNE_ESPRESSO__ defined with -mtune=bica
#endif
