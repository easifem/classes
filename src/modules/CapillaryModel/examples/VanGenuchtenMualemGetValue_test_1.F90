!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Saturation and permeability of the van Genuchten-Mualem model
!
! The parameters are, in this order, ng = 2, pg = 1, smin = 0.1,
! smax = 0.9 and k = 0.5. Then mg = 1 - 1 / ng = 0.5. For a suction
! s >= 0 the model gives
!
! - swe = 1 / (1 + (s / pg)**ng)**mg,
! - sw = (smax - smin) * swe + smin,
! - krw = swe**k * (1 - (1 - swe**(1 / mg))**mg)**2.
!
! The tests check that:
!
! - s = 0 gives sw = smax and krw = 1,
! - s = 1 gives swe = 1 / SQRT(2) and the Mualem krw,
! - with isSuction = false the input is a pressure p and s = -p,
! - the vector version gives the same values as the scalar version.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: params(5) = &
                        [2.0_DFP, 1.0_DFP, 0.1_DFP, 0.9_DFP, 0.5_DFP]
TYPE(VanGenuchtenMualemModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: zero suction is saturated
BLOCK
  REAL(DFP) :: sw, krw
  CALL obj%GetValue(params=params, suction=0.0_DFP, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw - 0.9_DFP) .LT. tol, "s = 0: sw = smax")
  CALL OK(ABS(krw - 1.0_DFP) .LT. tol, "s = 0: krw = 1")
END BLOCK

! Test 2: suction of 1
BLOCK
  REAL(DFP) :: sw, krw, swe, want
  swe = 1.0_DFP / SQRT(2.0_DFP)
  want = SQRT(swe) * (1.0_DFP - SQRT(0.5_DFP))**2
  CALL obj%GetValue(params=params, suction=1.0_DFP, isSuction=math%yes, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw - (0.8_DFP * swe + 0.1_DFP)) .LT. tol, "s = 1: sw")
  CALL OK(ABS(krw - want) .LT. tol, "s = 1: krw")
END BLOCK

! Test 3: pressure input, p = -1 is a suction of 1
BLOCK
  REAL(DFP) :: sw, krw, swe
  swe = 1.0_DFP / SQRT(2.0_DFP)
  CALL obj%GetValue(params=params, suction=-1.0_DFP, isSuction=math%no, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw - (0.8_DFP * swe + 0.1_DFP)) .LT. tol, "p = -1: sw")
END BLOCK

! Test 4: vector version
BLOCK
  REAL(DFP) :: suction(3), sw(3), krw(3), sw1, krw1
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  suction = [0.0_DFP, 1.0_DFP, 2.0_DFP]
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
  CALL OK(ABS(sw(3) - (0.8_DFP / SQRT(5.0_DFP) + 0.1_DFP)) .LT. tol, &
          "vector suction: s = 2")

  CALL obj%GetValue(params=params, suction=-suction, isSuction=math%no, &
                    sw=sw, krw=krw)
  CALL OK(ABS(sw(3) - (0.8_DFP / SQRT(5.0_DFP) + 0.1_DFP)) .LT. tol, &
          "vector pressure: p = -2")
END BLOCK

END PROGRAM main
