!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: SetSparsity for cells of different order
!
! The four cells have the orders 2, 1, 4 and 3. The test compares the
! pattern of the matrix with the connectivity of the cells.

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

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=4)
CALL obj%Initiate(order=[2, 1, 4, 3], mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", islocal=math%yes)
CALL OK(obj%GetTotalDOF() .EQ. 11, "total DOF")
CALL CheckPattern("orders 2, 1, 4, 3: ")

CALL obj%DEALLOCATE()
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
