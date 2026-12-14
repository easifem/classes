!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetSparsity of OneDimFEDOF on a mesh of 2 elements, order 2
!
! Dofs: vertex dofs 1, 2, 3; cell dof 4 in element 1, 5 in element 2.
! Element 1 couples dofs [1, 2, 4], element 2 couples [2, 3, 5].

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: CSRMatrixDeallocate => DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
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
TYPE(CSRMatrix_) :: mat
INTEGER(I4B) :: tdof

CALL e%SetQuietMode(math%yes)

CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

CALL obj%Initiate(order=2, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Lagrange", &
                  fetype=TypeFEVariableOpt%scalar, &
                  ipType=TypeQuadratureOpt%equidistance, &
                  basisType=TypePolynomialOpt%monomial, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)

tdof = obj%GetTotalDOF()
CALL Initiate(mat, ncol=tdof, nrow=tdof)
CALL obj%SetSparsity(mat=mat)

! Test 1: number of nonzeros
BLOCK
  ! rows 1..5 have 3, 5, 3, 3, 3 entries
  CALL OK(tdof .EQ. 5, "total dof is 5")
  CALL OK(GetNNZ(mat) .EQ. 17, "SetSparsity: nnz is 17")
END BLOCK

! Test 2: the sparsity pattern equals the element couplings
BLOCK
  REAL(DFP), ALLOCATABLE :: found(:, :)
  REAL(DFP) :: want(5, 5)

  want = 0.0_DFP
  want(1, [1, 2, 4]) = 1.0_DFP
  want(2, [1, 2, 3, 4, 5]) = 1.0_DFP
  want(3, [2, 3, 5]) = 1.0_DFP
  want(4, [1, 2, 4]) = 1.0_DFP
  want(5, [2, 3, 5]) = 1.0_DFP

  mat = 1.0_DFP
  found = mat
  CALL OK(ALL(SHAPE(found) .EQ. [5, 5]), "dense matrix is 5x5")
  CALL OK(ALL(found .EQ. want), "SetSparsity: pattern")
END BLOCK

CALL CSRMatrixDeallocate(mat)
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
