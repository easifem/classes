!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FixOrientOfNptrs and SetOrientation of the line DG elements
!
! LineH1DGLagrangeFE_ and LineH1DGHierarchicalFE_ are broken H1 spaces.
! They need no orientation. SetOrientation ignores its arguments, and
! FixOrientOfNptrs leaves the connectivity unchanged. The elements are
! made with their pointer constructors LineH1DGLagrangeFEPointer and
! LineH1DGHierarchicalFEPointer.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE LineH1DGHierarchicalFE_Class, ONLY: LineH1DGHierarchicalFE_
USE LineH1DGHierarchicalFE_Class, ONLY: LineH1DGHierarchicalFEPointer
USE LineH1DGLagrangeFE_Class, ONLY: LineH1DGLagrangeFE_
USE LineH1DGLagrangeFE_Class, ONLY: LineH1DGLagrangeFEPointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LineH1DGLagrangeFE_), POINTER :: lagFE
TYPE(LineH1DGHierarchicalFE_), POINTER :: hieFE
INTEGER(I4B) :: nptrs(4), ii

CALL e%SetQuietMode(math%yes)

! Test 1: the pointer constructors allocate empty elements
BLOCK
  lagFE => LineH1DGLagrangeFEPointer()
  hieFE => LineH1DGHierarchicalFEPointer()
  CALL OK(ASSOCIATED(lagFE), "LineH1DGLagrangeFEPointer allocates")
  CALL OK(.NOT. lagFE%isInit, "Lagrange DG element is not initiated")
  CALL OK(ASSOCIATED(hieFE), "LineH1DGHierarchicalFEPointer allocates")
  CALL OK(.NOT. hieFE%isInit, "Hierarchical DG element is not initiated")
END BLOCK

! Test 2: Lagrange DG keeps the connectivity of a cubic element
BLOCK
  CALL lagFE%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                      baseContinuity="H1", baseInterpolation="Lagrange", &
                      order=3_I4B, &
                      ipType=TypeInterpolationOpt%Equidistance, &
                      quadratureIsHomogeneous=.TRUE., &
                      quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL lagFE%SetOrientation(cellOrient=[-1_I4B], tCell=1_I4B)
  nptrs = [(ii, ii=1, 4)]
  CALL lagFE%FixOrientOfNptrs(nptrs=nptrs, tsize=4_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 4)]), &
          "Lagrange DG: connectivity unchanged")
END BLOCK

! Test 3: hierarchical DG keeps the connectivity of a cubic element
BLOCK
  CALL hieFE%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                      baseContinuity="H1", &
                      baseInterpolation="Hierarchical", &
                      cellOrder=[3_I4B], tcell=1_I4B, &
                      cellOrient=[1_I4B], &
                      ipType=TypeInterpolationOpt%Equidistance, &
                      quadratureIsHomogeneous=.TRUE., &
                      quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL hieFE%SetOrientation(cellOrient=[-1_I4B], tCell=1_I4B)
  nptrs = [(ii, ii=1, 4)]
  CALL hieFE%FixOrientOfNptrs(nptrs=nptrs, tsize=4_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 4)]), &
          "Hierarchical DG: connectivity unchanged")
END BLOCK

CALL lagFE%DEALLOCATE()
CALL hieFE%DEALLOCATE()
DEALLOCATE (lagFE)
DEALLOCATE (hieFE)
END PROGRAM main
