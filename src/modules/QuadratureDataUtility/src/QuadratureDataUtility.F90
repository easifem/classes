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
! The module writes the data to a VTKHDF file in two ways.
!
! - Point cloud: each quadrature point is a point of the grid. Use
!   `WriteQuadraturePointGrid` and `WriteQuadraturePointData`.
! - Cell data: each element of a mesh gets one value. Use
!   `WriteQuadratureCellData`.
!
! See also: [[GetQuadratureCellValue_]], [[WriteQuadraturePointGrid]],
! [[WriteQuadraturePointData]], [[WriteQuadratureCellData]]

MODULE QuadratureDataUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE
PRIVATE

PUBLIC :: GetQuadratureCellValue_
PUBLIC :: WriteQuadraturePointGrid
PUBLIC :: WriteQuadraturePointData
PUBLIC :: WriteQuadratureCellData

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
!
! See also: [[WriteQuadratureCellData]]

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

!----------------------------------------------------------------------------
!                                           WriteQuadraturePointGrid@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write the quadrature points as the grid of a VTKHDF file
!
! Writes a grid with one `VTK_VERTEX` cell for each quadrature point. The
! points follow the elements, and inside an element the point number.
! The columns `ips > nips(iel)` of `coord` are not written.
!
! Initiate `file` before the call. If the points do not move, call this
! routine once, before the first `BeginTimeStep`.
!
!```fortran
! CALL file%InitiateVTKHDF5(filename="quad.vtkhdf", mode="NEW", &
!                           vtkType="UnstructuredGrid", isTransient=.TRUE.)
! CALL WriteQuadraturePointGrid(file=file, coord=coord, nips=nips)
! CALL file%BeginTimeStep(time=time)
! CALL WriteQuadraturePointData(file=file, name="stress", val=stress, &
!                               nips=nips)
! CALL file%EndTimeStep()
!```
!
! Examples
!
! - [test 1](|classes|QuadratureDataUtility/examples/WriteQuadraturePointData_test_1.F90)
!
! See also: [[WriteQuadraturePointData]]

INTERFACE
  MODULE SUBROUTINE WriteQuadraturePointGrid(file, coord, nips)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: file
    !! VTKHDF file, open for writing
    REAL(DFP), INTENT(IN) :: coord(:, :, :)
    !! coordinates of the quadrature points, `(3, maxNips, nelem)`
    INTEGER(I4B), INTENT(IN) :: nips(:)
    !! number of points of each element, `(nelem)`
  END SUBROUTINE WriteQuadraturePointGrid
END INTERFACE

!----------------------------------------------------------------------------
!                                           WriteQuadraturePointData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write quadrature data as point data of the point cloud
!
! Writes one tuple with `SIZE(val, 1)` components for each quadrature
! point. Write the grid with `WriteQuadraturePointGrid` first, with the
! same `nips`. In a transient file, call this routine between
! `BeginTimeStep` and `EndTimeStep`.
!
! @note
! The routine writes the components in the given order. For a symmetric
! tensor, use the order `[11, 22, 33, 12, 23, 13]`. This is the order of a
! symmetric tensor with six components in VTK.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureDataUtility/examples/WriteQuadraturePointData_test_1.F90)
! - [test 2](|classes|QuadratureDataUtility/examples/WriteQuadratureCellData_test_1.F90)
!
! See also: [[WriteQuadraturePointGrid]], [[WriteQuadratureCellData]]

INTERFACE
  MODULE SUBROUTINE WriteQuadraturePointData(file, name, val, nips)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: file
    !! VTKHDF file with the grid of the quadrature points
    CHARACTER(*), INTENT(IN) :: name
    !! name of the data array
    REAL(DFP), INTENT(IN) :: val(:, :, :)
    !! data at the quadrature points, `(ncomp, maxNips, nelem)`
    INTEGER(I4B), INTENT(IN) :: nips(:)
    !! number of points of each element, `(nelem)`
  END SUBROUTINE WriteQuadraturePointData
END INTERFACE

!----------------------------------------------------------------------------
!                                            WriteQuadratureCellData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Write quadrature data as cell data of a mesh
!
! Computes one value for each element with
! [[GetQuadratureCellValue_]] and writes it as cell data. With `weight`,
! the value is the volume average. Without it, the value is the mean.
!
! The routine skips the elements without points. The grid of
! `GetVtkUnstructuredGridData` skips the inactive elements too, so each
! value goes to its own cell. Write this grid to `file` first.
! In a transient file, call this routine between `BeginTimeStep` and
! `EndTimeStep`.
!
! @note
! See [[WriteQuadraturePointData]] for the order of the components of a
! symmetric tensor.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureDataUtility/examples/WriteQuadratureCellData_test_1.F90)
!
! See also: [[GetQuadratureCellValue_]], [[WriteQuadraturePointData]]

INTERFACE
  MODULE SUBROUTINE WriteQuadratureCellData(file, name, val, nips, weight)
    CLASS(VtkHDF5File_), INTENT(INOUT) :: file
    !! VTKHDF file with the grid of the mesh
    CHARACTER(*), INTENT(IN) :: name
    !! name of the data array
    REAL(DFP), INTENT(IN) :: val(:, :, :)
    !! data at the quadrature points, `(ncomp, maxNips, nelem)`
    INTEGER(I4B), INTENT(IN) :: nips(:)
    !! number of points of each element, `(nelem)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: weight(:, :)
    !! integration weights, `(maxNips, nelem)`; if present, the routine
    !! writes the volume average
  END SUBROUTINE WriteQuadratureCellData
END INTERFACE

END MODULE QuadratureDataUtility
