!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Number of interpolation points of a tetrahedron element
!
! A tetrahedron of order p has (p + 1)(p + 2)(p + 3) / 6 points; the
! point type Center gives one point.
!
! Changes:
!
! - 2026-12-17: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: FE_ => TetrahedronH1LagrangeFE_
IMPLICIT NONE
TYPE(FE_) :: obj

CALL OK(obj%GetTotalInterpolationPoints( &
        order=[1_I4B], ipType=[TypeInterpolationOpt%Equidistance]) &
        .EQ. 4_I4B, "Order 1 has 4 points")
CALL OK(obj%GetTotalInterpolationPoints( &
        order=[3_I4B], ipType=[TypeInterpolationOpt%Equidistance]) &
        .EQ. 20_I4B, "Order 3 has 20 points")
CALL OK(obj%GetTotalInterpolationPoints( &
        order=[3_I4B], ipType=[TypeInterpolationOpt%Center]) &
        .EQ. 1_I4B, "Center gives one point")
END PROGRAM main
