!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate raises an error for a wrong number of points
!
! A linear tetrahedron needs four points. obj%Initiate of
! LagrangeSpace3D_ raises an error if x holds the eight corners of a
! hexahedron, and leaves obj as it is. SetStopOnError(.FALSE.) lets the
! program go on, so the test can count the errors.
!
! The checks of the errors need a debug build of easifemClasses.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE LagrangeSpace3D_Class, ONLY: LagrangeSpace3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeSpace3D_) :: obj
REAL(DFP) :: xhex(3, 8)
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

xhex = RESHAPE([-1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, -1.0_DFP, &
                1.0_DFP, -1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, &
                1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP], [3, 8])

! Test 1: eight points and a hexahedron match, so there is no error
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(x=xhex, order=1_I4B, varname1="x", varname2="y", &
                  varname3="z", elemType=Hexahedron)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
        "hexahedron, eight points: no error")

! Test 2: eight points and a tetrahedron do not match
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(x=xhex, order=1_I4B, varname1="x", varname2="y", &
                  varname3="z", elemType=Tetrahedron)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "tetrahedron, eight points: one error")

! Test 3: too few points for the order
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%Initiate(x=xhex, order=2_I4B, varname1="x", varname2="y", &
                  varname3="z", elemType=Hexahedron)
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "hexahedron of order 2, eight points: one error")

CALL obj%Deallocate()
CALL e%SetStopOnError(math%yes)

END PROGRAM main
