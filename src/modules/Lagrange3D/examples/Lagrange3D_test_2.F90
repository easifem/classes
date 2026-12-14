!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct all 3D Lagrange polynomials of an element
!
! Lagrange3D(xij, order, varname1, varname2, varname3, elemType)
! returns one Lagrange polynomial per point. Entry i is 1 at point i
! and 0 at the other points. The polynomials sum to 1 everywhere.
!
! Known bug: func_Lagrange3D4 does not allocate its ALLOCATABLE result
! before it fills it, so this test is expected to crash until that is
! fixed.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE Lagrange3D_Class, ONLY: Lagrange3D
USE Lagrange3D_Class, ONLY: Lagrange3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(3, 4)
TYPE(Lagrange3D_) :: obj(4)

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
               0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [3, 4])

obj = Lagrange3D(xij=xij, order=1_I4B, varname1="x", varname2="y", &
                 varname3="z", elemType=Tetrahedron)

! Test 1: Li(xj) = delta_ij
BLOCK
  INTEGER(I4B) :: ii, jj
  REAL(DFP) :: val
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, 4
    DO jj = 1, 4
      val = obj(ii)%EvalScalar(xij(1, jj), xij(2, jj), xij(3, jj))
      IF (ii .EQ. jj) THEN
        isok = isok .AND. ABS(val - 1.0_DFP) .LT. tol
      ELSE
        isok = isok .AND. ABS(val) .LT. tol
      END IF
    END DO
  END DO
  CALL OK(isok, "Li(xj) = delta_ij")
END BLOCK

! Test 2: the polynomials sum to 1 inside the tetrahedron
BLOCK
  REAL(DFP) :: s
  INTEGER(I4B) :: ii

  s = 0.0_DFP
  DO ii = 1, 4
    s = s + obj(ii)%EvalScalar(0.1_DFP, 0.2_DFP, 0.3_DFP)
  END DO
  CALL OK(ABS(s - 1.0_DFP) .LT. tol, "sum of Li(0.1, 0.2, 0.3) is 1")
END BLOCK

END PROGRAM main
