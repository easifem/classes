!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SetSparsity after a second Initiate and for a copy
!
! The object is first initiated with order 1 and then with order 3. The
! stored maximum size of the connectivity must follow, because
! SetSparsity uses it. A copy of the object gives the same pattern.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: math => TypeMathOpt
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: CSRMatrixDeallocate => DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj, obj2
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=3)

CALL obj%Initiate(order=1_I4B, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical")
CALL CheckPattern("order 1: ")

CALL obj%Initiate(order=3_I4B, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical")
CALL CheckPattern("order 3: ")

obj2 = obj
CALL obj%DEALLOCATE()
obj = obj2
CALL CheckPattern("copy of a copy: ")

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE CheckPattern(msg)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(CSRMatrix_) :: mat
  REAL(DFP), ALLOCATABLE :: found(:, :), want(:, :)
  INTEGER(I4B), ALLOCATABLE :: con(:)
  INTEGER(I4B) :: tdof, iel

  tdof = obj%GetTotalDOF()
  CALL Initiate(mat, ncol=tdof, nrow=tdof)
  CALL obj%SetSparsity(mat=mat)

  ! Two DOFs are coupled when they share a cell
  ALLOCATE (want(tdof, tdof))
  want = 0.0_DFP
  DO iel = 1, dom%GetTotalElements()
    con = obj%GetConnectivity(globalElement=iel, opt="All", &
                              islocal=math%yes)
    want(con, con) = 1.0_DFP
  END DO

  mat = 1.0_DFP
  found = mat
  CALL OK(ALL(SHAPE(found) .EQ. SHAPE(want)), msg//"size of the matrix")
  CALL OK(ALL(ABS(found - want) .LT. 1.0E-12_DFP), msg//"pattern")
  CALL CSRMatrixDeallocate(mat)
END SUBROUTINE CheckPattern
END PROGRAM main
