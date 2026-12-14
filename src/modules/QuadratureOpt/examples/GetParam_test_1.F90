!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the parameters of a QuadratureOpt
!
! GetParam returns each parameter whose argument is present. Array
! arguments (quadratureType, order, nips, alpha, beta, lambda) need at
! least three entries. The scalar arguments ending in 1, 2 or 3 give
! one direction.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(isHomogeneous=math%no, &
                  quadratureType=[ipopt%GaussLegendre, &
                                  ipopt%GaussLegendreLobatto, &
                                  ipopt%GaussLegendre], &
                  order=[1, 2, 3], alpha=[0.1_DFP, 0.2_DFP, 0.3_DFP], &
                  beta=[1.0_DFP, 2.0_DFP, 3.0_DFP], &
                  topoType=elemopt%hexahedron, nsd=3, xidim=3)

! Test 1: scalar quadrature types
BLOCK
  INTEGER(I4B) :: q1, q2, q3
  CALL obj%GetParam(quadratureType1=q1, quadratureType2=q2, &
                    quadratureType3=q3)
  CALL OK(q1 .EQ. ipopt%GaussLegendre, "GetParam: quadratureType1")
  CALL OK(q2 .EQ. ipopt%GaussLegendreLobatto, "GetParam: quadratureType2")
  CALL OK(q3 .EQ. ipopt%GaussLegendre, "GetParam: quadratureType3")
END BLOCK

! Test 2: scalar orders
BLOCK
  INTEGER(I4B) :: o1, o2, o3
  CALL obj%GetParam(order1=o1, order2=o2, order3=o3)
  CALL OK(o1 .EQ. 1 .AND. o2 .EQ. 2 .AND. o3 .EQ. 3, "GetParam: orders")
END BLOCK

! Test 3: alpha and beta, as arrays and as scalars
BLOCK
  REAL(DFP) :: alpha(3), beta2
  CALL obj%GetParam(alpha=alpha, beta2=beta2)
  CALL OK(ALL(ABS(alpha - [0.1_DFP, 0.2_DFP, 0.3_DFP]) .LT. tol), &
          "GetParam: alpha")
  CALL OK(ABS(beta2 - 2.0_DFP) .LT. tol, "GetParam: beta2")
END BLOCK

! Test 4: lambda keeps its default 0.5
BLOCK
  REAL(DFP) :: lambda1
  CALL obj%GetParam(lambda1=lambda1)
  CALL OK(ABS(lambda1 - 0.5_DFP) .LT. tol, "GetParam: default lambda")
END BLOCK

! Test 5: nsd and topoType
BLOCK
  INTEGER(I4B) :: nsd, topoType
  CALL obj%GetParam(nsd=nsd, topoType=topoType)
  CALL OK(nsd .EQ. 3, "GetParam: nsd")
  CALL OK(topoType .EQ. elemopt%hexahedron, "GetParam: topoType")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
