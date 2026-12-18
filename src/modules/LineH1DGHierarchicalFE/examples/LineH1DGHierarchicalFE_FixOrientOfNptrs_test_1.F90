!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: FixOrientOfNptrs and SetOrientation of LineH1DGHierarchicalFE_
!
! A cubic hierarchical line has 4 DOFs: two vertices and two inside the
! cell. The cell gets the orientation -1.
! Test 1: the pointer constructor allocates the element, and Initiate
! gives the cubic DOF count.
! Test 2: the DG element ignores the orientation and keeps the
! connectivity.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE LineH1DGHierarchicalFE_Class, ONLY: LineH1DGHierarchicalFEPointer
USE LineH1DGHierarchicalFE_Class, ONLY: LineH1DGHierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LineH1DGHierarchicalFE_), POINTER :: dgFE
INTEGER(I4B) :: nptrs(4), ii

CALL e%SetQuietMode(math%yes)

! Test 1: pointer constructor and cubic DOF count
BLOCK
  dgFE => LineH1DGHierarchicalFEPointer()
  CALL OK(ASSOCIATED(dgFE), "LineH1DGHierarchicalFEPointer allocates")
  CALL dgFE%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                     baseContinuity="H1", &
                     baseInterpolation="Hierarchical", &
                     cellOrder=[3_I4B], tcell=1_I4B, &
                     cellOrient=[1_I4B], &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL OK(dgFE%opt%GetTotalDOF() .EQ. 4_I4B, "cubic DOF count")
END BLOCK

! Test 2: the DG element keeps the connectivity
BLOCK
  CALL dgFE%SetOrientation(cellOrient=[-1_I4B], tCell=1_I4B)
  nptrs = [(ii, ii=1, 4)]
  CALL dgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=4_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 4)]), "DG: connectivity unchanged")
END BLOCK

CALL dgFE%DEALLOCATE()
DEALLOCATE (dgFE)
END PROGRAM main
