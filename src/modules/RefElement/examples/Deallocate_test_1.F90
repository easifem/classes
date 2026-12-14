!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RefTetrahedron_Class, ONLY: RefTetrahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RefTetrahedron_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(nsd=3, baseContinuity="H1", &
                  baseInterpolation="LagrangeInterpolation")

! Test 1: Deallocate removes the nodes
BLOCK
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  CALL OK(obj%GetNNE() .EQ. 4, "before: nne is 4")
  CALL obj%DEALLOCATE()
  xij = obj%GetNodeCoord()

  CALL OK(obj%GetNNE() .EQ. 0, "after: nne is 0")
  CALL OK(SIZE(xij) .EQ. 0, "after: no node coordinates")
  CALL OK(obj%GetNSD() .EQ. 0, "after: nsd is 0")
END BLOCK

! Test 2: the object can be initiated again
BLOCK
  INTEGER(I4B) :: nsd

  CALL obj%Initiate(nsd=3, baseContinuity="H1", &
                    baseInterpolation="LagrangeInterpolation")
  CALL obj%GetParam(nsd=nsd)
  CALL OK(nsd .EQ. 3 .AND. obj%GetNNE() .EQ. 4, "again: nsd 3, nne 4")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
