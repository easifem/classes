!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get and evaluate the basis functions of a 3D Lagrange space
!
! obj%GetBasis(i) of LagrangeSpace3D_ returns a copy of the i-th basis
! function as a Lagrange3D_. On the linear tetrahedron the functions are
! 1 - x - y - z, x, y and z. SetStopOnError(.FALSE.) lets the program go
! on after an error, so the last test can count the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE Lagrange3D_Class, ONLY: Lagrange3D_
USE LagrangeSpace3D_Class, ONLY: LagrangeSpace3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LagrangeSpace3D_) :: obj
REAL(DFP) :: x(3, 4)

CALL e%SetQuietMode(math%yes)

x = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
             0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
            [3, 4])
CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                  varname3="z", elemType=Tetrahedron)

! Test 1: values of the basis functions at (0.1, 0.2, 0.3)
BLOCK
  TYPE(Lagrange3D_) :: basis
  REAL(DFP) :: val(4)
  INTEGER(I4B) :: ii

  DO ii = 1, obj%GetTotalBasis()
    basis = obj%GetBasis(ii)
    val(ii) = basis%EvalScalar(0.1_DFP, 0.2_DFP, 0.3_DFP)
  END DO
  CALL OK(ABS(val(1) - 0.4_DFP) .LT. tol, "basis 1 is 1 - x - y - z")
  CALL OK(ABS(val(2) - 0.1_DFP) .LT. tol, "basis 2 is x")
  CALL OK(ABS(val(3) - 0.2_DFP) .LT. tol, "basis 3 is y")
  CALL OK(ABS(val(4) - 0.3_DFP) .LT. tol, "basis 4 is z")
END BLOCK

! Test 2: the result is a copy, freeing it does not change the space
BLOCK
  TYPE(Lagrange3D_) :: basis

  basis = obj%GetBasis(2_I4B)
  CALL basis%Deallocate()
  basis = obj%GetBasis(2_I4B)
  CALL OK(ABS(basis%EvalScalar(0.1_DFP, 0.2_DFP, 0.3_DFP) - 0.1_DFP) &
          .LT. tol, "basis 2 is still x")
END BLOCK

! Test 3: an index out of range raises an error
BLOCK
  TYPE(Lagrange3D_) :: basis
  INTEGER(I4B) :: nerr

  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  basis = obj%GetBasis(0_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, "i=0: one error")
  basis = obj%GetBasis(5_I4B)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 2, "i=5: one error")
  CALL e%SetStopOnError(math%yes)
END BLOCK

CALL obj%Deallocate()

END PROGRAM main
