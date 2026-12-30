C> @file
C> @brief Year, month, and day to day of year.
C> @author Ralph Jones @date 1985-08-31
C>         Hang Lei rewrite to meet new standard @date 2026-12-30

C> 0converts year, month and day to day of year.
C>
C> @param[in] IYR Year of century, 00-99 or year of era, 1901-2099
C> @param[in] IMO Month of year, 1-12
C> @param[in] IDA Day of month, 1-31
C> @param[out] JDY Day of year, 1-366
C>
C> @note This procedure is valid only from the years 1901-2099 inclusive.
C>
      SUBROUTINE W3FS13(IYR, IMO, IDA, JDY)
      IMPLICIT NONE
      INTEGER, INTENT(IN)  :: IYR, IMO, IDA
      INTEGER, INTENT(OUT) :: JDY
      INTEGER :: ISET, I
      INTEGER :: JTABLE(24)
      DATA JTABLE /
     &   0,   0,  31,  31,  60,  59,  91,  90, 121, 120, 152, 151,
     & 182, 181, 213, 212, 244, 243, 274, 273, 305, 304, 335, 334/

      IF (IMO .LT. 1 .OR. IMO .GT. 12) THEN
        JDY = -1
        RETURN
      END IF

C     Full Gregorian leap year rule (safe for 4-digit years)
      IF ((MOD(IYR, 4) .EQ. 0 .AND. MOD(IYR, 100) .NE. 0)
     &    .OR. (MOD(IYR, 400) .EQ. 0)) THEN
        ISET = 1
      ELSE
        ISET = 0
      END IF

      I = IMO * 2 - ISET
      JDY = JTABLE(I) + IDA
      RETURN
      END
