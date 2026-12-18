!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: FixOrientOfNptrs and SetOrientation of PyramidH1DGHierarchicalFE_
!
! PyramidH1DGHierarchicalFE_ is a broken H1 space, so it needs no
! orientation. SetOrientation ignores its arguments, and FixOrientOfNptrs
! leaves the connectivity unchanged. Neither routine reads the state of
! the element, so the test does not call Initiate.
! Test 1: the pointer constructor allocates an element that is not
! initiated.
! Test 2: edge 1 gets the orientation -1. The connectivity of the 5
! vertices stays unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PyramidH1DGHierarchicalFE_Class, ONLY: PyramidH1DGHierarchicalFEPointer
USE PyramidH1DGHierarchicalFE_Class, ONLY: PyramidH1DGHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PyramidH1DGHierarchicalFE_), POINTER :: dgFE
INTEGER(I4B) :: nptrs(5), edgeOrient(8), ii

CALL e%SetQuietMode(math%yes)

! Test 1: the pointer constructor allocates an empty element
dgFE => PyramidH1DGHierarchicalFEPointer()
CALL OK(ASSOCIATED(dgFE), "PyramidH1DGHierarchicalFEPointer allocates")
CALL OK(.NOT. dgFE%isInit, "element is not initiated")

! Test 2: the DG element keeps the connectivity
edgeOrient = 1_I4B
edgeOrient(1) = -1_I4B
CALL dgFE%SetOrientation(edgeOrient=edgeOrient, tEdge=8_I4B)
nptrs = [(ii, ii=1, 5)]
CALL dgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=5_I4B)
CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 5)]), "DG: connectivity unchanged")

DEALLOCATE (dgFE)
END PROGRAM main
