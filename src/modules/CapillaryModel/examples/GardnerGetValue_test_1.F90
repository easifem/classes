!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Saturation and relative permeability of the Gardner model
!
! The parameters are, in this order, pe = 1, pg = 2, smin = 0.1 and
! smax = 0.9. For a suction s the model gives
!
! - swe = 1 when s <= pe, else swe = exp((pe - s) / pg),
! - sw = (smax - smin) * swe + smin,
! - krw = swe.
!
! The tests check that:
!
! - a suction below pe gives sw = smax and krw = 1,
! - a suction of 5 gives swe = exp(-2),
! - with isSuction = false the input is a pressure p and s = -p,
! - the vector version gives the same values as the scalar version.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: params(4) = [1.0_DFP, 2.0_DFP, 0.1_DFP, 0.9_DFP]
TYPE(GardnerModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: suction below the entry value pe
BLOCK
  REAL(DFP) :: sw, krw
  CALL obj%GetValue(params=params, suction=0.5_DFP, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw - 0.9_DFP) .LT. tol, "s < pe: sw = smax")
  CALL OK(ABS(krw - 1.0_DFP) .LT. tol, "s < pe: krw = 1")
END BLOCK

! Test 2: suction above pe
BLOCK
  REAL(DFP) :: sw, krw, swe
  swe = EXP(-2.0_DFP)
  CALL obj%GetValue(params=params, suction=5.0_DFP, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw - (0.8_DFP * swe + 0.1_DFP)) .LT. tol, "s = 5: sw")
  CALL OK(ABS(krw - swe) .LT. tol, "s = 5: krw")
END BLOCK

! Test 3: pressure input, p = -5 is a suction of 5; p = 3 is saturated
BLOCK
  REAL(DFP) :: sw, krw, swe
  swe = EXP(-2.0_DFP)
  CALL obj%GetValue(params=params, suction=-5.0_DFP, isSuction=math%no, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw - (0.8_DFP * swe + 0.1_DFP)) .LT. tol, "p = -5: sw")
  CALL OK(ABS(krw - swe) .LT. tol, "p = -5: krw")

  CALL obj%GetValue(params=params, suction=3.0_DFP, isSuction=math%no, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw - 0.9_DFP) .LT. tol .AND. ABS(krw - 1.0_DFP) .LT. tol, &
          "p = 3: saturated")
END BLOCK

! Test 4: vector version
BLOCK
  REAL(DFP) :: suction(3), sw(3), krw(3), sw1, krw1
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  suction = [0.5_DFP, 1.0_DFP, 5.0_DFP]
  CALL obj%GetValue(params=params, suction=suction, isSuction=math%yes, &
                    sw=sw, krw=krw)

  isok = .TRUE.
  DO ii = 1, 3
    CALL obj%GetValue(params=params, suction=suction(ii), &
                      isSuction=math%yes, sw=sw1, krw=krw1)
    isok = isok .AND. ABS(sw(ii) - sw1) .LT. tol .AND. &
           ABS(krw(ii) - krw1) .LT. tol
  END DO
  CALL OK(isok, "vector suction: same as scalar")

  CALL obj%GetValue(params=params, suction=-suction, isSuction=math%no, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw(3) - (0.8_DFP * EXP(-2.0_DFP) + 0.1_DFP)) .LT. tol, &
          "vector pressure: sw")
END BLOCK

END PROGRAM main
