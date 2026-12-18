!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: FixOrientOfNptrs and SetOrientation of HexahedronH1DGLagrangeFE_
!
! HexahedronH1DGLagrangeFE_ is a broken H1 space, so it needs no
! orientation. SetOrientation ignores its arguments, and FixOrientOfNptrs
! leaves the connectivity unchanged. Neither routine reads the state of
! the element, so the test does not call Initiate.
! Test 1: the pointer constructor allocates an element that is not
! initiated.
! Test 2: edge 1 gets the orientation -1. The connectivity of the 8
! vertices stays unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE HexahedronH1DGLagrangeFE_Class, ONLY: HexahedronH1DGLagrangeFEPointer
USE HexahedronH1DGLagrangeFE_Class, ONLY: HexahedronH1DGLagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(HexahedronH1DGLagrangeFE_), POINTER :: dgFE
INTEGER(I4B) :: nptrs(8), edgeOrient(12), ii

CALL e%SetQuietMode(math%yes)

! Test 1: the pointer constructor allocates an empty element
dgFE => HexahedronH1DGLagrangeFEPointer()
CALL OK(ASSOCIATED(dgFE), "HexahedronH1DGLagrangeFEPointer allocates")
CALL OK(.NOT. dgFE%isInit, "element is not initiated")

! Test 2: the DG element keeps the connectivity
edgeOrient = 1_I4B
edgeOrient(1) = -1_I4B
CALL dgFE%SetOrientation(edgeOrient=edgeOrient, tEdge=12_I4B)
nptrs = [(ii, ii=1, 8)]
CALL dgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=8_I4B)
CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 8)]), "DG: connectivity unchanged")

DEALLOCATE (dgFE)
END PROGRAM main
