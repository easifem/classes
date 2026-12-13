!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Triangle_SetQuadratureType stores one type for all directions

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: types(3)
LOGICAL(LGT) :: isHomogeneous

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

! Test 1: the type is copied to all three directions
BLOCK
  CALL obj%Triangle_SetQuadratureType(quadratureType=qp%GaussLegendre)
  CALL obj%GetParam(quadratureType=types, &
                    quadratureIsHomogeneous=isHomogeneous)
  CALL OK(ALL(types .EQ. qp%GaussLegendre), "type in all directions")
  CALL OK(isHomogeneous, "homogeneous flag set")
END BLOCK

! Test 2: points can still be generated
BLOCK
  CALL obj%Triangle_GetQuadraturePoints(quad)
  CALL OK(GetTotalQuadraturePoints(quad) .GT. 0_I4B, "nonempty rule")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
