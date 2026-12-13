!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy the vertex coordinates of the reference triangle
!
! GetRefElemCoord writes one vertex per column of ans. Rows 1 to 3 hold
! the x, y and z coordinates. The triangle has three vertices in the
! plane z = 0. Its area depends on the reference domain: 0.5 for the
! unit triangle ("U") and 2 for the bi-unit triangle ("B").

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
REAL(DFP) :: coords(3, 4)
INTEGER(I4B) :: nrow, ncol
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

coords = -99.0_DFP
CALL obj%GetRefElemCoord(ans=coords, nrow=nrow, ncol=ncol)

! Test 1: three rows and three vertices
BLOCK
  CALL OK(nrow .EQ. 3_I4B, "nrow is 3")
  CALL OK(ncol .EQ. 3_I4B, "ncol is 3")
  CALL OK(ALL(coords(:, 4) .EQ. -99.0_DFP), "extra column untouched")
END BLOCK

! Test 2: vertices lie in the plane z = 0
BLOCK
  CALL OK(ALL(ABS(coords(3, 1:3)) .LT. tol), "z coordinates are zero")
END BLOCK

! Test 3: counterclockwise vertices and area of the reference domain
BLOCK
  REAL(DFP) :: area, expected
  CHARACTER(1) :: domain
  area = 0.5_DFP * ((coords(1, 2) - coords(1, 1)) * &
                    (coords(2, 3) - coords(2, 1)) - &
                    (coords(1, 3) - coords(1, 1)) * &
                    (coords(2, 2) - coords(2, 1)))
  CALL obj%GetParam(refElemDomain=domain)
  expected = 0.5_DFP
  IF (domain .EQ. "B") expected = 2.0_DFP
  CALL OK(ABS(area - expected) .LT. tol, "signed area of reference")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
