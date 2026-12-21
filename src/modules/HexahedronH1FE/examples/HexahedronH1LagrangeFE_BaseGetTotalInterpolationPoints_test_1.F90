!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Number of interpolation points of a hexahedron element
!
! A hexahedron with the orders p, q and r has (p + 1)(q + 1)(r + 1)
! points. One order serves all three directions. The point type Center
! gives one point.
!
! Changes:
!
! - 2026-12-18: checks the result of the implemented routine.

PROGRAM main
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: FE_ => HexahedronH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(FE_) :: obj

CALL OK(obj%GetTotalInterpolationPoints( &
        order=[1_I4B], ipType=[TypeInterpolationOpt%Equidistance]) &
        .EQ. 8_I4B, "Order 1 has 8 points")
CALL OK(obj%GetTotalInterpolationPoints( &
        order=[3_I4B], ipType=[TypeInterpolationOpt%Equidistance]) &
        .EQ. 64_I4B, "Order 3 has 64 points")
CALL OK(obj%GetTotalInterpolationPoints( &
        order=[1_I4B, 2_I4B, 3_I4B], &
        ipType=[TypeInterpolationOpt%Equidistance]) &
        .EQ. 24_I4B, "Orders 1, 2, 3 have 24 points")
CALL OK(obj%GetTotalInterpolationPoints( &
        order=[3_I4B], ipType=[TypeInterpolationOpt%Center]) &
        .EQ. 1_I4B, "Center gives one point")
END PROGRAM main
