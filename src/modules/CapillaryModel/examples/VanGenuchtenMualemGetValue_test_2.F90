!> author: Shion Shimizu
! date: 2026-12-20
! summary: Van Genuchten-Mualem model for a negative suction
!
! A negative suction is a positive fluid pressure: the soil is
! saturated. The model must give swe = 1, so sw = smax and krw = 1,
! as for a zero suction. The formula 1 / (1 + (s / pg)**ng)**mg is not
! used then: for a non-integer ng, (s / pg)**ng is NaN for s < 0, and
! for an integer ng it gives swe < 1.
!
! The parameters are ng, pg = 1, smin = 0.1, smax = 0.9 and k = 0.5,
! with ng = 1.5 and ng = 2. The tests check:
!
! - a negative suction with isSuction = true,
! - a positive pressure with isSuction = false,
! - the vector version, with saturated and unsaturated entries.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE VanGenuchtenMualemModel_Class, ONLY: VanGenuchtenMualemModel_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: smax = 0.9_DFP
REAL(DFP), PARAMETER :: ngs(2) = [1.5_DFP, 2.0_DFP]
TYPE(VanGenuchtenMualemModel_) :: obj
REAL(DFP) :: params(5)
INTEGER(I4B) :: ii
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

DO ii = 1, SIZE(ngs)
  params = [ngs(ii), 1.0_DFP, 0.1_DFP, smax, 0.5_DFP]
  label = "ng = "//CHAR(48 + INT(ngs(ii)))//"."// &
          CHAR(48 + NINT(10 * (ngs(ii) - INT(ngs(ii)))))

  ! Test 1: negative suction
  BLOCK
    REAL(DFP) :: sw, krw
    CALL obj%GetValue(params=params, suction=-1.0_DFP, &
                      isSuction=math%yes, sw=sw, krw=krw)
    CALL OK(ABS(sw - smax) .LT. tol, label//", s = -1: sw = smax")
    CALL OK(ABS(krw - 1.0_DFP) .LT. tol, label//", s = -1: krw = 1")
  END BLOCK

  ! Test 2: positive pressure
  BLOCK
    REAL(DFP) :: sw, krw
    CALL obj%GetValue(params=params, suction=1.0_DFP, &
                      isSuction=math%no, sw=sw, krw=krw)
    CALL OK(ABS(sw - smax) .LT. tol, label//", p = 1: sw = smax")
    CALL OK(ABS(krw - 1.0_DFP) .LT. tol, label//", p = 1: krw = 1")
  END BLOCK

  ! Test 3: vector of suctions
  BLOCK
    REAL(DFP) :: sw(3), krw(3), sw1, krw1
    CALL obj%GetValue(params=params, suction=1.0_DFP, &
                      isSuction=math%yes, sw=sw1, krw=krw1)
    CALL obj%GetValue(params=params, suction=[-2.0_DFP, 0.0_DFP, &
                      1.0_DFP], isSuction=math%yes, sw=sw, krw=krw)
    CALL OK(ALL(ABS(sw(1:2) - smax) .LT. tol) .AND. &
            ALL(ABS(krw(1:2) - 1.0_DFP) .LT. tol), &
            label//", vector suction: saturated entries")
    CALL OK(ABS(sw(3) - sw1) .LT. tol .AND. ABS(krw(3) - krw1) .LT. tol, &
            label//", vector suction: s = 1 as scalar")
  END BLOCK

  ! Test 4: vector of pressures
  BLOCK
    REAL(DFP) :: sw(3), krw(3), sw1, krw1
    CALL obj%GetValue(params=params, suction=1.0_DFP, &
                      isSuction=math%yes, sw=sw1, krw=krw1)
    CALL obj%GetValue(params=params, suction=[2.0_DFP, 0.5_DFP, &
                      -1.0_DFP], isSuction=math%no, sw=sw, krw=krw)
    CALL OK(ALL(ABS(sw(1:2) - smax) .LT. tol) .AND. &
            ALL(ABS(krw(1:2) - 1.0_DFP) .LT. tol), &
            label//", vector pressure: saturated entries")
    CALL OK(ABS(sw(3) - sw1) .LT. tol .AND. ABS(krw(3) - krw1) .LT. tol, &
            label//", vector pressure: p = -1 as s = 1")
  END BLOCK
END DO

END PROGRAM main
