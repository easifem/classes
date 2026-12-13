!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate restores defaults after an initiate and evaluation

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: elemsd
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: order, tCell, tFace, tEdge
LOGICAL(LGT) :: isIso, isBroken

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, isBrokenSpace=math%yes, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

! Fill the work arrays before cleanup
CALL obj%Triangle_GetQuadraturePoints(quad)
CALL obj%TriangleH1LagFE_GetLocalElemShapeData(elemsd=elemsd, quad=quad)

CALL obj%DEALLOCATE()

! Test 1: scalar settings go back to their defaults
BLOCK
  CALL OK(obj%GetNSD() .EQ. 0_I4B, "nsd is zero")
  CALL OK(obj%GetTotalDOF() .EQ. 0_I4B, "tdof is zero")
  CALL OK(obj%GetTopologyType() .EQ. 0_I4B, "topology is zero")
END BLOCK

! Test 2: order and activity flags are cleared
BLOCK
  CALL obj%GetParam(order=order, isIsotropicOrder=isIso, &
                    tCellOrder=tCell, tFaceOrder=tFace, tEdgeOrder=tEdge, &
                    isBrokenSpace=isBroken)
  CALL OK(order .EQ. 0_I4B, "order is zero")
  CALL OK(.NOT. isIso, "isotropic flag is cleared")
  CALL OK(tCell + tFace + tEdge .EQ. 0_I4B, "active sizes are zero")
  CALL OK(.NOT. isBroken, "broken-space flag is cleared")
END BLOCK

! Test 3: family codes return to Lagrange and H1
BLOCK
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", "default family")
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "default continuity")
END BLOCK

! Test 4: the object can be initiated again
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[2_I4B])
  CALL OK(obj%GetTotalDOF() .EQ. 4_I4B, "reuse after Deallocate")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
