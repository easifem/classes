!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: IsInitiated and Deallocate of OneDimFEDOF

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

! mesh of 2 elements on [0, 1], 3 nodes
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "new object: not initiated")
END BLOCK

! Test 2: Initiate makes the object initiated
BLOCK
  CALL InitiateFEDOF(order=2)
  CALL OK(obj%IsInitiated(), "Initiate: initiated")
  ! 3 vertex dofs + one cell dof in each of 2 elements
  CALL OK(obj%GetTotalDOF() .EQ. 5, "Initiate: total dof is 5")
END BLOCK

! Test 3: Deallocate resets the object
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate: not initiated")
  CALL OK(obj%GetTotalDOF() .EQ. 0, "Deallocate: total dof is 0")
  CALL OK(.NOT. ASSOCIATED(obj%GetFEPointer()), &
          "Deallocate: fe not associated")
  CALL OK(.NOT. ASSOCIATED(obj%GetMeshPointer()), &
          "Deallocate: mesh not associated")
END BLOCK

! Test 4: Deallocate of an empty object does nothing
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate twice: not initiated")
END BLOCK

! Test 5: the object can be initiated again after Deallocate
BLOCK
  CALL InitiateFEDOF(order=1)
  CALL OK(obj%IsInitiated(), "re-Initiate: initiated")
  CALL OK(obj%GetTotalDOF() .EQ. 3, "re-Initiate: total dof is 3")
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE InitiateFEDOF(order)
  INTEGER(I4B), INTENT(IN) :: order
  CALL obj%Initiate(order=order, mesh=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    fetype=TypeFEVariableOpt%scalar, &
                    ipType=TypeQuadratureOpt%equidistance, &
                    basisType=TypePolynomialOpt%monomial, &
                    quadratureType=TypeQuadratureOpt%gaussLegendre)
END SUBROUTINE InitiateFEDOF

END PROGRAM main
