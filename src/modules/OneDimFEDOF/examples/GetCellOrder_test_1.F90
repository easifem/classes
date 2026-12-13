!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetCellOrder, GetMaxTotalConnectivity and DOF numbering of
! OneDimFEDOF with a different order in each element
!
! Mesh: 2 elements, 3 nodes. Element 1 has order 1, element 2 order 3.
! Vertex dofs: 1, 2, 3. Element 1 has no cell dof.
! Element 2 has cell dofs 4, 5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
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

CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

CALL obj%Initiate(order=[1, 3], mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Lagrange", &
                  fetype=TypeFEVariableOpt%scalar, &
                  ipType=TypeQuadratureOpt%equidistance, &
                  basisType=TypePolynomialOpt%monomial, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)

! Test 1: GetCellOrder returns the order of each element
BLOCK
  CALL OK(obj%GetCellOrder(globalElement=1) .EQ. 1, &
          "GetCellOrder: element 1")
  CALL OK(obj%GetCellOrder(globalElement=2) .EQ. 3, &
          "GetCellOrder: element 2")
  CALL OK(obj%GetCellOrder(globalElement=2, islocal=math%yes) .EQ. 3, &
          "GetCellOrder: element 2, islocal")
END BLOCK

! Test 2: total dof is 3 vertex dofs + 0 + 2 cell dofs
BLOCK
  CALL OK(obj%GetTotalDOF() .EQ. 5, "GetTotalDOF: 5")
  CALL OK(obj%GetTotalDOF(globalElement=1) .EQ. 2, &
          "GetTotalDOF: element 1 has 2 dofs")
  CALL OK(obj%GetTotalDOF(globalElement=2) .EQ. 4, &
          "GetTotalDOF: element 2 has 4 dofs")
END BLOCK

! Test 3: connectivity of element 2 (all dofs)
BLOCK
  INTEGER(I4B) :: ans(10), tsize
  CALL obj%GetConnectivity_(ans=ans, tsize=tsize, opt="A", &
                            globalElement=2)
  CALL OK(tsize .EQ. 4, "GetConnectivity_: element 2 tsize")
  CALL OK(ALL(ans(1:tsize) .EQ. [2, 3, 4, 5]), &
          "GetConnectivity_: element 2 dofs")
END BLOCK

! Test 4: element 1 has no cell dof
BLOCK
  INTEGER(I4B) :: ans(10), tsize
  CALL obj%GetCellDOF(globalElement=1, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0, "GetCellDOF: element 1 has none")
  CALL OK(obj%GetTotalCellDOF(globalElement=1) .EQ. 0, &
          "GetTotalCellDOF: element 1 is 0")
END BLOCK

! Test 5: max connectivity is the largest element dof count
BLOCK
  CALL OK(obj%GetMaxTotalConnectivity() .EQ. 4, &
          "GetMaxTotalConnectivity: 4")
  ! the second call returns the stored value
  CALL OK(obj%GetMaxTotalConnectivity() .EQ. 4, &
          "GetMaxTotalConnectivity: second call 4")
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
