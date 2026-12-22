! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Routines for data stored at the quadrature points
!
! This module works on plain arrays. They hold one column for each
! quadrature point of each element, for example the stress.
!
! - `val(ncomp, maxNips, nelem)`: the data. `val(:, ips, iel)` belongs to
!   point `ips` of the local element `iel`.
! - `nips(nelem)`: the number of points of each element. It is zero for
!   an inactive element.
! - `weight(maxNips, nelem)`: the integration weights.
!
! `GetQuadraturePointData_` of `FEDOF_` gives `nips` and `weight`.
!
! See also: [[GetQuadratureCellValue_]]

MODULE QuadratureDataUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: GetQuadratureCellValue_

!----------------------------------------------------------------------------
!                                            GetQuadratureCellValue_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Get one value for each element from quadrature data
!
! Returns one value for each element and component. The routine treats
! each component alone. It does not allocate `ans`.
!
! - With `weight`, the value is the volume average.
! - Without `weight`, the value is the mean over the points.
!
! An element without points gets the value zero.
!
! The number of elements is `SIZE(nips)`, and the number of components is
! `SIZE(val, 1)`. The routine does not read `val` and `weight` beyond the
! points of an element.
!
! Formula:
!   The volume average, with the weights \( w_q \) of the element, is
!   $$ f_e = \frac{\sum_q w_q f_q}{\sum_q w_q} $$
!
!   The mean over the \( n \) points is
!   $$ f_e = \frac{1}{n} \sum_q f_q $$
!
!```fortran
! CALL fedof%GetQuadraturePointData_(geofedof=geofedof, coord=coord, &
!                                    nips=nips, weight=weight)
! CALL GetQuadratureCellValue_(ans=ans, val=stress, nips=nips, &
!                              weight=weight)
!```
!
! Examples
!
! - [test 1](|classes|QuadratureDataUtility/examples/GetQuadratureCellValue_test_1.F90)

INTERFACE
  MODULE SUBROUTINE GetQuadratureCellValue_(ans, val, nips, weight)
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! value of each element; the size must be at least `(ncomp, nelem)`
    REAL(DFP), INTENT(IN) :: val(:, :, :)
    !! data at the quadrature points, `(ncomp, maxNips, nelem)`
    INTEGER(I4B), INTENT(IN) :: nips(:)
    !! number of points of each element, `(nelem)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: weight(:, :)
    !! integration weights, `(maxNips, nelem)`; if present, `ans` is the
    !! volume average
  END SUBROUTINE GetQuadratureCellValue_
END INTERFACE

END MODULE QuadratureDataUtility
