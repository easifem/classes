!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetMeshPointer and GetFEPointer of OneDimFEDOF

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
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

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)

CALL dom%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4)

! Test 1: pointers of a new object are not associated
BLOCK
  CALL OK(.NOT. ASSOCIATED(obj%GetMeshPointer()), &
          "new object: mesh not associated")
  CALL OK(.NOT. ASSOCIATED(obj%GetFEPointer()), &
          "new object: fe not associated")
END BLOCK

CALL obj%Initiate(order=2, mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Lagrange", &
                  fetype=TypeFEVariableOpt%scalar, &
                  ipType=TypeQuadratureOpt%equidistance, &
                  basisType=TypePolynomialOpt%monomial, &
                  quadratureType=TypeQuadratureOpt%gaussLegendre)

! Test 2: GetMeshPointer points to the mesh given to Initiate
BLOCK
  CLASS(OneDimDomain_), POINTER :: meshptr
  meshptr => obj%GetMeshPointer()
  CALL OK(ASSOCIATED(meshptr, dom), "GetMeshPointer: points to dom")
  CALL OK(meshptr%GetTotalElements() .EQ. 4, &
          "GetMeshPointer: 4 elements")
  meshptr => NULL()
END BLOCK

! Test 3: GetFEPointer gives the finite element made by Initiate
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: feptr
  feptr => obj%GetFEPointer()
  CALL OK(ASSOCIATED(feptr), "GetFEPointer: associated")
  CALL OK(feptr%GetBaseInterpolation() .EQ. "LAGR", &
          "GetFEPointer: Lagrange element")
  feptr => NULL()
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

END PROGRAM main
