*  The pointers that ECH_ORDER_PNTR has registered, and the pointers to the
*  arrays to which they belong. There is room for one for each object that
*  can be accessed at a time, MAX_ACCESS_COUNT in ECH_USE_RDCTN.INC.
      INTEGER MAX_ORDER_PNTRS
      PARAMETER ( MAX_ORDER_PNTRS = 300 )
      INTEGER ORDER_BASE( MAX_ORDER_PNTRS )
      INTEGER ORDER_PNTR( MAX_ORDER_PNTRS )
      COMMON / ECH_ORDER_PNTRS / ORDER_BASE, ORDER_PNTR
