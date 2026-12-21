!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy (assignment) of OneDimFEDOF
!
! The copy has all data of the source and its own finite element. Both
! objects point to the same mesh. Deallocating the copy leaves the source
! as it was.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj, obj2
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)

! mesh of 4 elements on [0, 1], 5 nodes
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=4)

CALL obj%Initiate(order=3, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Lagrange", &
                  fetype=TypeFEVariableOpt%scalar, &
                  ipType=TypeQuadratureOpt%equidistance, &
                  basisType=TypePolynomialOpt%monomial, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)

! Test 1: Copy by the Copy method
BLOCK
  CALL obj2%Copy(obj)
  CALL OK(obj2%IsInitiated(), "Copy: initiated")
  ! 5 vertex dofs + 2 cell dofs in each of 4 elements
  CALL OK(obj2%GetTotalDOF() .EQ. 13, "Copy: total dof is 13")
  CALL OK(obj2%GetTotalDOF() .EQ. obj%GetTotalDOF(), &
          "Copy: same total dof as source")
  CALL OK(obj2%GetCaseName() .EQ. "H1LAGR", "Copy: case name")
  CALL OK(obj2%GetCellOrder(globalElement=4) .EQ. 3, "Copy: cell order")
  CALL OK(ALL(obj2%GetConnectivity(globalElement=2, opt="A") &
              .EQ. obj%GetConnectivity(globalElement=2, opt="A")), &
          "Copy: connectivity")
END BLOCK

! Test 2: Copy by assignment
BLOCK
  TYPE(OneDimFEDOF_) :: obj3
  obj3 = obj
  CALL OK(obj3%IsInitiated(), "assignment: initiated")
  CALL OK(obj3%GetTotalDOF() .EQ. 13, "assignment: total dof is 13")
  obj3 = obj3
  CALL OK(obj3%GetTotalDOF() .EQ. 13, "assignment: obj = obj")

  ! the copy has its own finite element
  CALL obj3%SetFE(globalElement=1)
  CALL obj3%DEALLOCATE()
  CALL OK(obj%GetMaxTotalQuadraturePoints() .EQ. 4, &
          "assignment: source is independent")
END BLOCK

! Test 3: Copy of an empty object gives an empty object
BLOCK
  TYPE(OneDimFEDOF_) :: empty
  obj2 = empty
  CALL OK(.NOT. obj2%IsInitiated(), "Copy of empty: not initiated")
  CALL OK(obj2%GetTotalDOF() .EQ. 0, "Copy of empty: total dof is 0")
END BLOCK

CALL obj2%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
