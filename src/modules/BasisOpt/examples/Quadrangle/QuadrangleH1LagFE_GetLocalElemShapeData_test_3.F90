!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Quadrangle Lagrange shapes reuse the coefficients
!
! Each test compares `obj`, which keeps its coefficients between calls, with
! an object that is initiated again. `Display` shows `firstCall`, which is
! false while `obj` can reuse the coefficients.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: TypePolynomialOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE
INTEGER(I4B), PARAMETER :: equi = TypeInterpolationOpt%Equidistance
INTEGER(I4B), PARAMETER :: other = TypeInterpolationOpt%GaussLegendreLobatto
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(BasisOpt_) :: obj, obj2
TYPE(ElemShapeData_) :: shapes, facets
TYPE(QuadraturePoint_) :: quad, facetQuad

CALL e%SetQuietMode(math%yes)
CALL InitiateBasis(obj, order=4_I4B, ipType=equi, quadOrder=8_I4B)

! Test 1: the coefficients are reused after the first call
BLOCK
  CALL OK(IsFirstCall(obj), "new object: coefficients not ready")
  CALL CheckShapes(obj, order=4_I4B, ipType=equi, quadOrder=8_I4B, &
                   msg="order 4, first call")
  CALL OK(.NOT. IsFirstCall(obj), "coefficients are ready")
  CALL CheckShapes(obj, order=4_I4B, ipType=equi, quadOrder=8_I4B, &
                   msg="order 4, second call")
  CALL CheckShapes(obj, order=4_I4B, ipType=equi, quadOrder=3_I4B, &
                   msg="order 4, other quadrature points")
END BLOCK

! Test 2: the same order keeps the coefficients, a new order does not
BLOCK
  CALL obj%SetOrder(order=4_I4B)
  CALL OK(.NOT. IsFirstCall(obj), "same order keeps the coefficients")
  CALL CheckShapes(obj, order=4_I4B, ipType=equi, quadOrder=8_I4B, &
                   msg="same order")

  CALL obj%SetOrder(order=3_I4B)
  CALL OK(IsFirstCall(obj), "new order resets the coefficients")
  CALL CheckShapes(obj, order=3_I4B, ipType=equi, quadOrder=8_I4B, &
                   msg="order 4 to 3")

  CALL obj%SetIsotropicOrder(order=5_I4B)
  CALL CheckShapes(obj, order=5_I4B, ipType=equi, quadOrder=8_I4B, &
                   msg="order 3 to 5")
END BLOCK

! Test 3: a facet evaluation keeps the coefficients of the cell
BLOCK
  CALL obj%Quadrangle_GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=2_I4B)
  CALL obj%QuadrangleH1LagFE_GetLocalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
    localFaceNumber=2_I4B)
  CALL OK(ABS(SUM(facets%N(1:facets%nns, 1)) - 1.0_DFP) .LT. tol, &
          "facet: partition of unity")
  CALL OK(.NOT. IsFirstCall(obj), "facet call keeps the coefficients")
  CALL CheckShapes(obj, order=5_I4B, ipType=equi, quadOrder=8_I4B, &
                   msg="cell after facet")
END BLOCK

! Test 4: SetParam with a new ipType or basisType
BLOCK
  CALL obj%SetParam(ipType=other)
  CALL OK(IsFirstCall(obj), "new ipType resets the coefficients")
  CALL CheckShapes(obj, order=5_I4B, ipType=other, quadOrder=8_I4B, &
                   msg="new ipType")

  CALL obj%SetParam(basisType=[1_I4B, 1_I4B, 1_I4B] &
                    * TypePolynomialOpt%Legendre)
  CALL OK(IsFirstCall(obj), "new basisType resets the coefficients")
  CALL CheckShapes(obj, order=5_I4B, ipType=other, quadOrder=8_I4B, &
                   msg="new basisType")
END BLOCK

! Test 5: anisotropic orders
BLOCK
  CALL obj%SetAnisotropicOrder(anisoOrder=[4_I4B])
  CALL OK(IsFirstCall(obj), "anisoOrder resets the coefficients")
  CALL CheckShapes(obj, order=4_I4B, ipType=other, quadOrder=8_I4B, &
                   msg="anisoOrder 4")
  CALL obj%SetAnisotropicOrder(anisoOrder=[4_I4B])
  CALL OK(.NOT. IsFirstCall(obj), "same anisoOrder keeps the coefficients")
  CALL obj%SetAnisotropicOrder(anisoOrder=[2_I4B])
  CALL CheckShapes(obj, order=2_I4B, ipType=other, quadOrder=8_I4B, &
                   msg="anisoOrder 2")
  CALL obj%SetAnisotropicOrder(anisoOrder=[2_I4B, 3_I4B])
  CALL obj%Quadrangle_GetQuadraturePoints(quad)
  CALL obj%QuadrangleH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL OK(shapes%nns .EQ. 12_I4B, "anisoOrder [2, 3]: twelve functions")
  CALL obj%SetIsotropicOrder(order=3_I4B)
  CALL CheckShapes(obj, order=3_I4B, ipType=other, quadOrder=8_I4B, &
                   msg="back to order 3")
END BLOCK

! Test 6: a copy has its own coefficients
BLOCK
  obj2 = obj
  CALL OK(.NOT. IsFirstCall(obj2), "copy keeps the coefficients")
  CALL obj%SetOrder(order=2_I4B)
  CALL CheckShapes(obj, order=2_I4B, ipType=other, quadOrder=8_I4B, &
                   msg="source after a new order")
  CALL CheckShapes(obj2, order=3_I4B, ipType=other, quadOrder=8_I4B, &
                   msg="copy")
  CALL obj%DEALLOCATE()
  CALL InitiateBasis(obj, order=3_I4B, ipType=equi, quadOrder=8_I4B)
  CALL CheckShapes(obj, order=3_I4B, ipType=equi, quadOrder=8_I4B, &
                   msg="initiated again")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()

CONTAINS

SUBROUTINE InitiateBasis(basis, order, ipType, quadOrder)
  TYPE(BasisOpt_), INTENT(INOUT) :: basis
  INTEGER(I4B), INTENT(IN) :: order, ipType, quadOrder

  CALL basis%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                      baseContinuity="H1", baseInterpolation="Lagrange", &
                      order=order, ipType=ipType, &
                      quadratureIsHomogeneous=math%yes, &
                      quadratureIsOrder=math%yes, &
                      quadratureOrder=[quadOrder])
END SUBROUTINE InitiateBasis

! Compares the shapes of basis with those of an object initiated here
SUBROUTINE CheckShapes(basis, order, ipType, quadOrder, msg)
  TYPE(BasisOpt_), INTENT(INOUT) :: basis
  INTEGER(I4B), INTENT(IN) :: order, ipType, quadOrder
  CHARACTER(*), INTENT(IN) :: msg

  TYPE(BasisOpt_) :: fresh
  TYPE(ElemShapeData_) :: ans, expected
  TYPE(QuadraturePoint_) :: points
  INTEGER(I4B) :: m, n

  CALL InitiateBasis(fresh, order, ipType, quadOrder)
  CALL fresh%Quadrangle_GetQuadraturePoints(points)
  CALL fresh%QuadrangleH1LagFE_GetLocalElemShapeData(elemsd=expected, &
                                              quad=points)
  CALL basis%QuadrangleH1LagFE_GetLocalElemShapeData(elemsd=ans, quad=points)
  m = expected%nns
  n = expected%nips

  CALL OK(ans%nns .EQ. m, msg//": number of functions")
  CALL OK(ALL(ABS(ans%N(1:m, 1:n) - expected%N(1:m, 1:n)) .LT. tol), &
          msg//": values")
  CALL OK(ALL(ABS(ans%dNdXi(1:m, 1:2, 1:n) &
                  - expected%dNdXi(1:m, 1:2, 1:n)) .LT. tol), &
          msg//": gradients")
  CALL fresh%DEALLOCATE()
END SUBROUTINE CheckShapes

! Reads firstCall from the output of Display
FUNCTION IsFirstCall(basis) RESULT(ans)
  TYPE(BasisOpt_), INTENT(INOUT) :: basis
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL(LGT) :: isFound

  ans = .FALSE.
  isFound = .FALSE.
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL basis%Display(msg="basis", unitno=unitno)
  REWIND (unitno)
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, "firstCall:") .EQ. 0) CYCLE readLines
    isFound = .TRUE.
    ans = INDEX(line, "T", back=.TRUE.) .GT. 0
  END DO readLines
  CLOSE (unitno)
  IF (.NOT. isFound) CALL OK(.FALSE., "Display shows firstCall")
END FUNCTION IsFirstCall

END PROGRAM main
