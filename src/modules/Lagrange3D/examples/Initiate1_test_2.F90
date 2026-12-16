!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate1 raises an error for a wrong number of points
!
! A linear tetrahedron needs four points. obj%Initiate1 raises an error
! if xij holds the eight corners of a hexahedron, and leaves obj as it
! is. Lagrange3D(xij, order, ...), which returns all polynomials, raises
! the same error. SetStopOnError(.FALSE.) lets the program go on, so the
! test can count the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE Lagrange3D_Class, ONLY: Lagrange3D
USE Lagrange3D_Class, ONLY: Lagrange3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xtet(3, 4), xhex(3, 8)
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

xtet = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
               [3, 4])
xhex = RESHAPE([-1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, -1.0_DFP, &
                1.0_DFP, -1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, &
                1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP], [3, 8])

! Test 1: Initiate1 accepts four points and refuses eight
BLOCK
  TYPE(Lagrange3D_) :: obj

  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate1(i=2_I4B, xij=xtet, order=1_I4B, varname1="x", &
                     varname2="y", varname3="z", elemType=Tetrahedron)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
          "Initiate1, four points: no error")

  CALL obj%Initiate1(i=2_I4B, xij=xhex, order=1_I4B, varname1="x", &
                     varname2="y", varname3="z", elemType=Tetrahedron)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Initiate1, eight points: one error")
  CALL OK(ABS(obj%EvalScalar(0.1_DFP, 0.2_DFP, 0.3_DFP) - 0.1_DFP) &
          .LT. tol, "Initiate1: obj is still L2 = x")
END BLOCK

! Test 2: the function that returns all polynomials
BLOCK
  TYPE(Lagrange3D_) :: obj(8)

  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj = Lagrange3D(xij=xhex, order=1_I4B, varname1="x", varname2="y", &
                   varname3="z", elemType=Tetrahedron)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "Lagrange3D, eight points: one error")
END BLOCK

CALL e%SetStopOnError(math%yes)

END PROGRAM main
