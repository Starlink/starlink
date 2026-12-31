#if !defined(AIO_MACROS)
#define AIO_MACROS

#include "f77.h"			/* Starlink C <-> Fortran interface */

#define AIO__MXFMTLEN        30

typedef
  enum
    {
    AIO_T_CHAR, AIO_T_INTEGER, AIO_T_LOGICAL, AIO_T_REAL, AIO_T_DOUBLE
    }
  AIOtypeCode;


/* Fortran convertors from a data element to a formatted string. The
   numeric and logical convertors take the data array as an untyped
   address; the character convertor also takes its element length. */
typedef void (*AIOconvertor)( INTEGER(s1), INTEGER(s2), INTEGER(s3),
                              INTEGER(s4), INTEGER(s5), INTEGER(s6),
                              INTEGER(s7), void *data,
                              INTEGER_ARRAY(indices), CHARACTER(fmt),
                              CHARACTER(str), INTEGER(status)
                              TRAIL(fmt) TRAIL(str) );
typedef void (*AIOcharConvertor)( INTEGER(s1), INTEGER(s2), INTEGER(s3),
                                  INTEGER(s4), INTEGER(s5), INTEGER(s6),
                                  INTEGER(s7), char *data,
                                  INTEGER_ARRAY(indices), CHARACTER(fmt),
                                  CHARACTER(str), INTEGER(status)
                                  TRAIL(data) TRAIL(fmt) TRAIL(str) );

typedef
  struct
    {
    AIOtypeCode		type;		/* Convert for this type */
    int			size;		/* Element size in bytes */
    char		*fmt;		/* Format to use */
    int			fmtlen;		/* Length of *fmt for Fortran */
    union
      {
      AIOconvertor	num;		/* Convertor for numeric types */
      AIOcharConvertor	chr;		/* Convertor for character type */
      }			func;		/* Convertor function */
    }
  AIOformatControl;

/*
 *  Convertor prototypes
 */
F77_SUBROUTINE(aio_itoc)( INTEGER(s1), INTEGER(s2), INTEGER(s3),
                           INTEGER(s4), INTEGER(s5), INTEGER(s6),
                           INTEGER(s7), void *data,
                           INTEGER_ARRAY(indices), CHARACTER(fmt),
                           CHARACTER(str), INTEGER(status)
                           TRAIL(fmt) TRAIL(str) );
F77_SUBROUTINE(aio_rtoc)( INTEGER(s1), INTEGER(s2), INTEGER(s3),
                           INTEGER(s4), INTEGER(s5), INTEGER(s6),
                           INTEGER(s7), void *data,
                           INTEGER_ARRAY(indices), CHARACTER(fmt),
                           CHARACTER(str), INTEGER(status)
                           TRAIL(fmt) TRAIL(str) );
F77_SUBROUTINE(aio_dtoc)( INTEGER(s1), INTEGER(s2), INTEGER(s3),
                           INTEGER(s4), INTEGER(s5), INTEGER(s6),
                           INTEGER(s7), void *data,
                           INTEGER_ARRAY(indices), CHARACTER(fmt),
                           CHARACTER(str), INTEGER(status)
                           TRAIL(fmt) TRAIL(str) );
F77_SUBROUTINE(aio_ltoc)( INTEGER(s1), INTEGER(s2), INTEGER(s3),
                           INTEGER(s4), INTEGER(s5), INTEGER(s6),
                           INTEGER(s7), void *data,
                           INTEGER_ARRAY(indices), CHARACTER(fmt),
                           CHARACTER(str), INTEGER(status)
                           TRAIL(fmt) TRAIL(str) );
F77_SUBROUTINE(aio_ctoc)( INTEGER(s1), INTEGER(s2), INTEGER(s3),
                           INTEGER(s4), INTEGER(s5), INTEGER(s6),
                           INTEGER(s7), char *data,
                           INTEGER_ARRAY(indices), CHARACTER(fmt),
                           CHARACTER(str), INTEGER(status)
                           TRAIL(data) TRAIL(fmt) TRAIL(str) );

#endif
