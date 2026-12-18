!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: FixOrientOfNptrs of QuadrangleH1DGHierarchicalFE_
!
! A cubic hierarchical quadrangle has 16 DOFs: 4 vertices, two DOFs on
! each edge and 4 inside the cell. Face 1 gets the orientation -1.
! The element is made with QuadrangleH1DGHierarchicalFEPointer.
! Test 1: the pointer constructor allocates the target.
! Test 2: the DG element ignores the orientation and keeps the
! connectivity.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadrangleH1DGHierarchicalFE_Class, ONLY: &
  QuadrangleH1DGHierarchicalFE_
USE QuadrangleH1DGHierarchicalFE_Class, ONLY: &
  QuadrangleH1DGHierarchicalFEPointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadrangleH1DGHierarchicalFE_), POINTER :: dgFE
INTEGER(I4B) :: nptrs(16), orient(3, 4), faceOrder(3, 4), ii

CALL e%SetQuietMode(math%yes)

faceOrder = 3_I4B
orient = 1_I4B

! Test 1: pointer constructor allocates the target
BLOCK
  dgFE => QuadrangleH1DGHierarchicalFEPointer()
  CALL OK(ASSOCIATED(dgFE), &
          "QuadrangleH1DGHierarchicalFEPointer allocates")
  CALL dgFE%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                     baseContinuity="H1", baseInterpolation="Hierarchical", &
                     cellOrder=[3_I4B, 3_I4B, 3_I4B], tcell=2_I4B, &
                     cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                     faceOrder=faceOrder, faceOrient=orient, &
                     tface=4_I4B, &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL OK(dgFE%opt%GetTotalDOF() .EQ. 16_I4B, "cubic DOF count")
END BLOCK

! Test 2: DG element keeps the connectivity
BLOCK
  orient(1, 1) = -1_I4B
  CALL dgFE%SetOrientation(faceOrient=orient, tFace=4_I4B)
  nptrs = [(ii, ii=1, 16)]
  CALL dgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=16_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 16)]), "DG: connectivity unchanged")
END BLOCK

CALL dgFE%DEALLOCATE()
DEALLOCATE (dgFE)

END PROGRAM main
