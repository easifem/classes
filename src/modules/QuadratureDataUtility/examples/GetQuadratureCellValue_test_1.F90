!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Volume average and mean of quadrature data
!
! There are three elements with 4, 0 and 2 points and two components.
! The columns without a point hold a large number, so the test fails if
! the routine reads them.
!
! In element 3 the first component is 2 and 6, with the weights 1 and 3.
! So the volume average is 5 and the mean is 4.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadratureDataUtility, ONLY: GetQuadratureCellValue_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP, unused = 1.0E+10_DFP
INTEGER(I4B), PARAMETER :: ncomp = 2, maxNips = 4, nelem = 3
INTEGER(I4B), PARAMETER :: nips(nelem) = [4, 0, 2]
REAL(DFP) :: val(ncomp, maxNips, nelem), weight(maxNips, nelem)
REAL(DFP) :: average(ncomp, nelem), mean(ncomp, nelem)

CALL e%SetQuietMode(math%yes)

weight = unused
weight(:, 1) = [0.1_DFP, 0.2_DFP, 0.3_DFP, 0.4_DFP]
weight(1:2, 3) = [1.0_DFP, 3.0_DFP]

! Test 1: a constant field gives the constant
BLOCK
  val = unused
  val(1, 1:4, 1) = 7.0_DFP
  val(2, 1:4, 1) = -3.0_DFP
  val(1, 1:2, 3) = 7.0_DFP
  val(2, 1:2, 3) = -3.0_DFP
  average = unused
  mean = unused
  CALL GetQuadratureCellValue_(ans=average, val=val, nips=nips, &
                               weight=weight)
  CALL GetQuadratureCellValue_(ans=mean, val=val, nips=nips)
  CALL OK(IsClose(average(:, 1), [7.0_DFP, -3.0_DFP]) .AND. &
          IsClose(average(:, 3), [7.0_DFP, -3.0_DFP]), &
          "constant field: volume average")
  CALL OK(IsClose(mean(:, 1), [7.0_DFP, -3.0_DFP]) .AND. &
          IsClose(mean(:, 3), [7.0_DFP, -3.0_DFP]), &
          "constant field: mean")
END BLOCK

! Test 2: a field with different values at the points
BLOCK
  REAL(DFP) :: volume, total(ncomp), expected(ncomp)
  INTEGER(I4B) :: iel, ips

  val = unused
  val(1, 1:4, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  val(2, 1:4, 1) = [4.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP]
  val(1, 1:2, 3) = [2.0_DFP, 6.0_DFP]
  val(2, 1:2, 3) = [-1.0_DFP, 1.0_DFP]
  average = unused
  mean = unused
  CALL GetQuadratureCellValue_(ans=average, val=val, nips=nips, &
                               weight=weight)
  CALL GetQuadratureCellValue_(ans=mean, val=val, nips=nips)

  CALL OK(IsClose(average(:, 1), [3.0_DFP, 0.4_DFP]), &
          "element 1: volume average")
  CALL OK(IsClose(average(:, 3), [5.0_DFP, 0.5_DFP]), &
          "element 3: volume average")
  CALL OK(IsClose(mean(:, 1), [2.5_DFP, 1.0_DFP]), "element 1: mean")
  CALL OK(IsClose(mean(:, 3), [4.0_DFP, 0.0_DFP]), "element 3: mean")
  CALL OK(IsClose(average(:, 2), [0.0_DFP, 0.0_DFP]) .AND. &
          IsClose(mean(:, 2), [0.0_DFP, 0.0_DFP]), &
          "element without points: zero")

  ! sum of volume * average is the integral over all points
  total = 0.0_DFP
  expected = 0.0_DFP
  DO iel = 1, nelem
    volume = SUM(weight(1:nips(iel), iel))
    total = total + volume * average(:, iel)
    DO ips = 1, nips(iel)
      expected = expected + weight(ips, iel) * val(:, ips, iel)
    END DO
  END DO
  CALL OK(IsClose(total, expected), "volume average keeps the integral")
END BLOCK

CONTAINS

! True if all components of a and b agree
PURE FUNCTION IsClose(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL :: ans
  ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION IsClose

END PROGRAM main
