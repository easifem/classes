!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Set the quadrature type of a tetrahedron element
!
! SetQuadratureType uses one type for all directions: the first of
! quadratureType(1), quadratureType1, quadratureType2 and
! quadratureType3 that is present.
!
! Changes:
!
! - 2026-12-17: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
USE TetrahedronH1LagrangeFE_Class, ONLY: &
  NewFE => TetrahedronH1LagrangeFEPointer
IMPLICIT NONE
TYPE(FE_), POINTER :: obj
INTEGER(I4B) :: types(3)

obj => NewFE(order=1_I4B, nsd=3_I4B, &
             ipType=TypeInterpolationOpt%Equidistance, &
             quadratureOrder=[2_I4B])

CALL obj%SetQuadratureType(quadratureType=[qp%GaussLegendreLobatto])
CALL obj%opt%GetParam(quadratureType=types)
CALL OK(ALL(types .EQ. qp%GaussLegendreLobatto), &
        "quadratureType(1) in all directions")

CALL obj%SetQuadratureType(quadratureType3=qp%GaussLegendre)
CALL obj%opt%GetParam(quadratureType=types)
CALL OK(ALL(types .EQ. qp%GaussLegendre), &
        "quadratureType3 in all directions")

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
