! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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

MODULE VTKPlot_Class
USE GlobalData, ONLY: DFP, I4B
USE BaseType, ONLY: iface_SpaceFunction
USE String_Class, ONLY: String
USE ExceptionHandler_Class, ONLY: e
USE AbstractPlot_Class, ONLY: AbstractPlot_
IMPLICIT NONE
PRIVATE
PUBLIC :: VTKPlot_
PUBLIC :: VTKPlotPointer_

CHARACTER(*), PARAMETER :: modName = "VTKPlot_Class"

!----------------------------------------------------------------------------
!                                                                     VTKPlot_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot engine that writes VTK files
!
! `VTKPlot_` extends [[AbstractPlot_]]. It writes structured grids and
! scatter data to VTK files, which you can open in ParaView.
!
! The type adds no components. It uses `plotEngine` of the parent type
! and gives it the value `PLOT_ENGINE_VTK`.
!
! - `Initiate`, `DEALLOCATE` and `Display` manage the object.
! - `Plot` and `Surface` write structured grid files (`.vts`).
! - `Scatter3D` writes scatter plots.
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Initiate_test_1.F90)
!   with `Initiate`
! - [test 1](|classes|VTKPlot/examples/Plot_test_1.F90)
!   with `Plot`

TYPE, EXTENDS(AbstractPlot_) :: VTKPlot_
CONTAINS
  PRIVATE
  !!
  !! @ConstructorMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => Plot_Initiate
  !! Sets the plot engine to VTK
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => Plot_Deallocate
  !! Resets the plot engine to VTK
  PROCEDURE, PUBLIC, PASS(obj) :: Display => Plot_Display
  !! Displays the plot engine name and a message
  !!
  !! @StructuredGridMethods
  !!
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x1y1
  !! Plots a grid built from vectors x and y
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x1y1f
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x1y1z1
  !! Plots a grid built from vectors x, y and z
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x1y1z1w1
  !! Plots a grid built from vectors x, y and z with one data set
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x3y3z3w2
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x2y2
  !! Plots a 2D grid given by the arrays x and y
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x2y2w2
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x2y2w2b
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x2y2w3
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x2y2f
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x3y3z3
  !! Plots a 3D grid given by the arrays x, y and z
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x3y3z3w3
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x3y3z3w4
  PROCEDURE, PUBLIC, PASS(obj) :: vts_plot_x3y3z3f
  GENERIC, PUBLIC :: Plot => vts_plot_x1y1, vts_plot_x1y1f, &
    vts_plot_x1y1z1, vts_plot_x1y1z1w1, vts_plot_x3y3z3w2, &
    vts_plot_x2y2, vts_plot_x2y2w2, vts_plot_x2y2w2b, &
    vts_plot_x2y2w3, vts_plot_x2y2f, vts_plot_x3y3z3, &
    vts_plot_x3y3z3w3, vts_plot_x3y3z3w4, vts_plot_x3y3z3f

  PROCEDURE, PUBLIC, PASS(obj) :: vts_surface_x1y1f
  PROCEDURE, PUBLIC, PASS(obj) :: vts_surface_x2y2f
  GENERIC, PUBLIC :: Surface => vts_surface_x1y1f, vts_surface_x2y2f
  !!
  !! @Scatter3D
  !!
  PROCEDURE, PASS(obj) :: plot_scatter3D_1
  PROCEDURE, PASS(obj) :: plot_scatter3D_2
  PROCEDURE, PASS(obj) :: plot_scatter3D_3
  PROCEDURE, PASS(obj) :: plot_scatter3D_4
  GENERIC, PUBLIC :: Scatter3D => plot_scatter3D_1, plot_scatter3D_2, &
    plot_scatter3D_3, plot_scatter3D_4

END TYPE VTKPlot_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a [[VTKPlot_]] object
!
! Use this type to keep an array of pointers to plot objects.

TYPE :: VTKPlotPointer_
  CLASS(VTKPlot_), POINTER :: ptr => NULL()
  !! pointer to the plot object, null by default
END TYPE VTKPlotPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Initiate the plot object
!
! This routine sets the plot engine of `obj` to `PLOT_ENGINE_VTK`.
!
! Changes:
!   - 2026-12-22: no `param` argument; it was not used (#1151).
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Initiate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Plot_Initiate(obj)
    CLASS(VTKPlot_), INTENT(INOUT) :: obj
    !! the plot object
  END SUBROUTINE Plot_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Deallocate the plot object
!
! This routine sets the plot engine of `obj` to `PLOT_ENGINE_VTK`.
! The type holds no other data, so nothing else needs release.
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Plot_Deallocate(obj)
    CLASS(VTKPlot_), INTENT(INOUT) :: obj
    !! the plot object
  END SUBROUTINE Plot_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Display the plot object
!
! This routine prints one line: `msg`, followed by `# PLOT ENGINE : VTK`.
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Plot_Display(obj, msg, unitno)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    CHARACTER(*), INTENT(IN) :: msg
    !! message to print with the object
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; if absent, `Display` picks its default
  END SUBROUTINE Plot_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 2D structured grid built from the vectors x and y
!
! This routine builds a mesh grid from `x` and `y` at `z = 0`. It writes
! the grid to a VTK structured grid file. The file has no point data.
!
! This is a specific form of the generic `Plot`.
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Plot_test_1.F90)
!
! See also: [[VTKPlot_:vts_plot_x2y2]], [[VTKPlot_:vts_plot_x1y1z1]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x1y1(obj, x, y, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! grid points along the x axis
    REAL(DFP), INTENT(IN) :: y(:)
    !! grid points along the y axis
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x1y1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 3D structured grid built from the vectors x, y and z
!
! This routine builds a mesh grid from `x`, `y` and `z`. It writes the
! grid to a VTK structured grid file. The file has no point data.
!
! This is a specific form of the generic `Plot`.
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Plot_test_1.F90)
!
! See also: [[VTKPlot_:vts_plot_x3y3z3]], [[VTKPlot_:vts_plot_x1y1z1w1]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x1y1z1(obj, x, y, z, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! grid points along the x axis
    REAL(DFP), INTENT(IN) :: y(:)
    !! grid points along the y axis
    REAL(DFP), INTENT(IN) :: z(:)
    !! grid points along the z axis
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x1y1z1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 3D structured grid from vectors, with one data set
!
! This routine builds a mesh grid from `x`, `y` and `z`. It writes the
! grid to a VTK structured grid file. The file holds the values of `w`
! as point data named `label`.
!
! This is a specific form of the generic `Plot`.
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Plot_test_2.F90)
!
! See also: [[VTKPlot_:vts_plot_x1y1z1]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x1y1z1w1(obj, x, y, z, w, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! grid points along the x axis
    REAL(DFP), INTENT(IN) :: y(:)
    !! grid points along the y axis
    REAL(DFP), INTENT(IN) :: z(:)
    !! grid points along the z axis
    REAL(DFP), INTENT(IN) :: w(:)
    !! values of the data set, one for each grid point
    CHARACTER(*), INTENT(IN) :: label
    !! name of the data set
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x1y1z1w1
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 3D structured grid with several data sets
!
! This routine writes the grid given by `x`, `y` and `z` to a VTK
! structured grid file. It adds each column of `w` as point data, named
! by the matching entry of `label`.
!
! This is a specific form of the generic `Plot`.
!
! Each column of `w` lists values in the storage order of `x`. The first
! index of `x` runs fastest.
!
! @note
! `x`, `y` and `z` must have the same shape. `SIZE(label)` must equal
! `SIZE(w, 2)`. A debug build checks this: it raises an error and
! writes no file.
! @endnote
!
! Changes:
!   - 2026-12-22: checks the input only in a debug build (#1186).
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Plot_test_2.F90)
!
! See also: [[VTKPlot_:vts_plot_x3y3z3w3]], [[VTKPlot_:vts_plot_x3y3z3w4]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x3y3z3w2(obj, x, y, z, w, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :, :)
    !! y coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: z(:, :, :)
    !! z coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: w(:, :)
    !! data sets, one per column; `SIZE(w, 1)` is the number of grid points
    TYPE(string), INTENT(IN) :: label(:)
    !! name of each data set, `SIZE(label) = SIZE(w, 2)`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x3y3z3w2
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 2D structured grid given by the arrays x and y
!
! This routine writes the grid to a VTK structured grid file. The `z`
! coordinate of every point is zero. The file has no point data.
!
! This is a specific form of the generic `Plot`.
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Plot_test_1.F90)
!
! See also: [[VTKPlot_:vts_plot_x1y1]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x2y2(obj, x, y, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :)
    !! y coordinate of each grid point, same shape as `x`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x2y2
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 2D structured grid with one data set
!
! This routine writes the grid given by `x` and `y` to a VTK structured
! grid file. The `z` coordinate of every point is zero. The file holds
! the values of `w` as point data named `label`.
!
! This is a specific form of the generic `Plot`.
!
! @note
! `x`, `y` and `w` must have the same shape.
! @endnote
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Plot_test_2.F90)
!
! See also: [[VTKPlot_:vts_plot_x2y2w2b]], [[VTKPlot_:vts_plot_x2y2w3]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x2y2w2(obj, x, y, w, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :)
    !! y coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: w(:, :)
    !! value of the data set at each grid point, same shape as `x`
    CHARACTER(*), INTENT(IN) :: label
    !! name of the data set
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x2y2w2
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 2D structured grid with several data sets
!
! This routine writes the grid given by `x` and `y` to a VTK structured
! grid file. The `z` coordinate of every point is zero. It adds each
! column of `w` as point data, named by the matching entry of `label`.
!
! This is a specific form of the generic `Plot`.
!
! Each column of `w` lists values in the storage order of `x`. The first
! index of `x` runs fastest.
!
! @note
! `x` and `y` must have the same shape. `SIZE(label)` must equal
! `SIZE(w, 2)`. Otherwise the routine raises an error and writes no file.
! @endnote
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Plot_test_2.F90)
!
! See also: [[VTKPlot_:vts_plot_x2y2w2]], [[VTKPlot_:vts_plot_x2y2w3]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x2y2w2b(obj, x, y, w, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :)
    !! y coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: w(:, :)
    !! data sets, one per column; `SIZE(w, 1)` is the number of grid points
    TYPE(String), INTENT(IN) :: label(:)
    !! name of each data set, `SIZE(label) = SIZE(w, 2)`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x2y2w2b
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 2D structured grid with several data sets
!
! This routine writes the grid given by `x` and `y` to a VTK structured
! grid file. The `z` coordinate of every point is zero. It adds each
! slice `w(:, :, j)` as point data, named by the entry `label(j)`.
!
! This is a specific form of the generic `Plot`.
!
! @note
! `x`, `y` and each slice of `w` must have the same shape.
! `SIZE(label)` must equal `SIZE(w, 3)`. Otherwise the routine raises an
! error and writes no file.
! @endnote
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Plot_test_2.F90)
!
! See also: [[VTKPlot_:vts_plot_x2y2w2]], [[VTKPlot_:vts_plot_x2y2w2b]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x2y2w3(obj, x, y, w, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :)
    !! y coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: w(:, :, :)
    !! data sets; `w(:, :, j)` is the data set `j` at each grid point
    TYPE(String), INTENT(IN) :: label(:)
    !! name of each data set, `SIZE(label) = SIZE(w, 3)`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x2y2w3
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 3D structured grid given by the arrays x, y and z
!
! This routine writes the grid to a VTK structured grid file. The file
! has no point data.
!
! This is a specific form of the generic `Plot`.
!
! @note
! `x`, `y` and `z` must have the same shape. A debug build checks this:
! it raises an error and writes no file.
! @endnote
!
! Changes:
!   - 2026-12-22: checks the input only in a debug build. After an error
!     it returns and writes no file; before, it went on (#1186).
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Plot_test_1.F90)
! - [test 4](|classes|VTKPlot/examples/Plot_test_4.F90)
!
! See also: [[VTKPlot_:vts_plot_x1y1z1]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x3y3z3(obj, x, y, z, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :, :)
    !! y coordinate of each grid point
    REAL(DFP), INTENT(IN) :: z(:, :, :)
    !! z coordinate of each grid point
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x3y3z3
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 3D structured grid with one data set
!
! This routine writes the grid given by `x`, `y` and `z` to a VTK
! structured grid file. The file holds the values of `w` as point data
! named `label`.
!
! This is a specific form of the generic `Plot`.
!
! @note
! `x`, `y` and `z` must have the same shape. A debug build checks this:
! it raises an error and writes no file. `w` should have that shape too.
! @endnote
!
! Changes:
!   - 2026-12-22: checks the input only in a debug build. After an error
!     it returns and writes no file; before, it went on (#1186).
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Plot_test_2.F90)
!
! See also: [[VTKPlot_:vts_plot_x3y3z3w4]], [[VTKPlot_:vts_plot_x3y3z3]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x3y3z3w3(obj, x, y, z, w, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :, :)
    !! y coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: z(:, :, :)
    !! z coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: w(:, :, :)
    !! value of the data set at each grid point, same shape as `x`
    CHARACTER(*), INTENT(IN) :: label
    !! name of the data set
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x3y3z3w3
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Plot a 3D structured grid with several data sets
!
! This routine writes the grid given by `x`, `y` and `z` to a VTK
! structured grid file. It adds each slice `w(:, :, :, j)` as point
! data, named by the entry `label(j)`.
!
! This is a specific form of the generic `Plot`.
!
! @note
! `x`, `y` and `z` must have the same shape. `SIZE(label)` must equal
! `SIZE(w, 4)`. A debug build checks this: it raises an error and
! writes no file.
! @endnote
!
! Changes:
!   - 2026-12-22: checks the input only in a debug build (#1186).
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Plot_test_2.F90)
!
! See also: [[VTKPlot_:vts_plot_x3y3z3w2]], [[VTKPlot_:vts_plot_x3y3z3w3]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x3y3z3w4(obj, x, y, z, w, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :, :)
    !! y coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: z(:, :, :)
    !! z coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: w(:, :, :, :)
    !! data sets; `w(:, :, :, j)` is the data set `j` at each grid point
    TYPE(String), INTENT(IN) :: label(:)
    !! name of each data set, `SIZE(label) = SIZE(w, 4)`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x3y3z3w4
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Scatter3D@ScatterMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-10
! summary: Scatter plot of 3D points, with `z` as point data
!
! This routine writes the points `(x, y, z)` to a VTK PolyData file.
! The file is in ASCII format. It also stores one point data array with
! the name `label`. The array is the vector `(0, 0, z)` at each point.
! Each point is also a vertex cell, so a viewer such as ParaView
! draws the points.
!
! The routine creates the file and closes it again.
! It is a specific form of the generic `Scatter3D`.
!
! @note
! `x`, `y` and `z` must have the same size.
! @endnote
!
! Changes:
!   - 2026-12-22: writes one vertex cell per point. Before, the file had
!     no cells, so ParaView drew nothing in its default view (#1185).
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Scatter3D_test_1.F90)
! - [test 3](|classes|VTKPlot/examples/Scatter3D_test_3.F90)
!   the vertex cells
!
! See also: [[VTKPlot_:plot_scatter3D_2]], [[VTKPlot_:plot_scatter3D_3]],
! [[VTKPlot_:plot_scatter3D_4]]

INTERFACE
  MODULE SUBROUTINE plot_scatter3D_1(obj, x, y, z, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x coordinate of each point
    REAL(DFP), INTENT(IN) :: y(:)
    !! y coordinate of each point, same size as `x`
    REAL(DFP), INTENT(IN) :: z(:)
    !! z coordinate of each point, same size as `x`
    CHARACTER(*), INTENT(IN) :: label
    !! name of the point data array
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vtp`
  END SUBROUTINE plot_scatter3D_1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Scatter3D@ScatterMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Scatter plot of 3D points with several data sets in `z`
!
! This routine writes the points to a VTK PolyData file in binary
! format. The x and y coordinates are `x` and `y`. The z coordinate is
! the first column of `z`.
!
! Each column of `z` is also a point data set. The data set `j` gets
! the name `label` followed by the number `j`, for example `u1`, `u2`.
! Each point is also a vertex cell, so a viewer such as ParaView
! draws the points.
!
! The routine creates the file and closes it again.
! It is a specific form of the generic `Scatter3D`.
!
! @note
! `SIZE(x)`, `SIZE(y)` and `SIZE(z, 1)` must be equal.
! @endnote
!
! Changes:
!   - 2026-12-22: writes one vertex cell per point. Before, the file had
!     no cells, so ParaView drew nothing in its default view (#1185).
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Scatter3D_test_2.F90)
! - [test 3](|classes|VTKPlot/examples/Scatter3D_test_3.F90)
!   the vertex cells
!
! See also: [[VTKPlot_:plot_scatter3D_1]], [[VTKPlot_:plot_scatter3D_4]]

INTERFACE
  MODULE SUBROUTINE plot_scatter3D_2(obj, x, y, z, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x coordinate of each point
    REAL(DFP), INTENT(IN) :: y(:)
    !! y coordinate of each point, same size as `x`
    REAL(DFP), INTENT(IN) :: z(:, :)
    !! `z(:, j)` is the data set `j` at each point, `SIZE(z, 1) = SIZE(x)`
    CHARACTER(*), INTENT(IN) :: label
    !! prefix of the data set names
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vtp`
  END SUBROUTINE plot_scatter3D_2
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Scatter3D@ScatterMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Scatter plot of 2D points in the plane z = 0
!
! This routine plots the points `(x, y, 0)`. It calls the form of
! `Scatter3D` that takes `x`, `y` and `z`, with `z` equal to zero.
! The file holds one point data array named `label`. Its values are zero.
! Each point is also a vertex cell, so a viewer such as ParaView
! draws the points.
!
! The routine creates the file and closes it again.
! It is a specific form of the generic `Scatter3D`.
!
! @note
! `x` and `y` must have the same size.
! @endnote
!
! Changes:
!   - 2026-12-22: writes one vertex cell per point. Before, the file had
!     no cells, so ParaView drew nothing in its default view (#1185).
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Scatter3D_test_1.F90)
! - [test 3](|classes|VTKPlot/examples/Scatter3D_test_3.F90)
!   the vertex cells
!
! See also: [[VTKPlot_:plot_scatter3D_1]]

INTERFACE
  MODULE SUBROUTINE plot_scatter3D_3(obj, x, y, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x coordinate of each point
    REAL(DFP), INTENT(IN) :: y(:)
    !! y coordinate of each point, same size as `x`
    CHARACTER(*), INTENT(IN) :: label
    !! name of the point data array
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vtp`
  END SUBROUTINE plot_scatter3D_3
END INTERFACE

!----------------------------------------------------------------------------
!                                                 Scatter3D@ScatterMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-10
! summary: Scatter plot of 3D points with several data sets in `w`
!
! This routine writes the points `(x, y, z)` to a VTK PolyData file in
! binary format. Each column of `w` is a point data set. The data set
! `j` gets the name `label` followed by the number `j`, for example
! `w1`, `w2`.
! Each point is also a vertex cell, so a viewer such as ParaView
! draws the points.
!
! The routine creates the file and closes it again.
! It is a specific form of the generic `Scatter3D`.
!
! @note
! `x`, `y` and `z` must have the same size, and `SIZE(w, 1)` must
! equal that size. A debug build checks this: it raises an error and
! writes no file.
! @endnote
!
! Changes:
!   - 2026-12-22: writes one vertex cell per point. Before, the file had
!     no cells, so ParaView drew nothing in its default view (#1185).
!   - 2026-12-22: checks the input only in a debug build. After an error
!     it returns and writes no file; before, it went on (#1186).
!
! Examples
!
! - [test 2](|classes|VTKPlot/examples/Scatter3D_test_2.F90)
! - [test 3](|classes|VTKPlot/examples/Scatter3D_test_3.F90)
!   the vertex cells
!
! See also: [[VTKPlot_:plot_scatter3D_1]], [[VTKPlot_:plot_scatter3D_2]]

INTERFACE
  MODULE SUBROUTINE plot_scatter3D_4(obj, x, y, z, w, label, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! x coordinate of each point
    REAL(DFP), INTENT(IN) :: y(:)
    !! y coordinate of each point, same size as `x`
    REAL(DFP), INTENT(IN) :: z(:)
    !! z coordinate of each point, same size as `x`
    REAL(DFP), INTENT(IN) :: w(:, :)
    !! `w(:, j)` is the data set `j` at each point, `SIZE(w, 1) = SIZE(x)`
    CHARACTER(*), INTENT(IN) :: label
    !! prefix of the data set names
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vtp`
  END SUBROUTINE plot_scatter3D_4
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot a function on a 2D structured grid built from x and y
!
! This routine builds a mesh grid from `x` and `y` at `z = 0`. It
! evaluates `f` at each grid point. It writes the grid to a VTK
! structured grid file, with the values of `f` as point data named `f`.
!
! This is a specific form of the generic `Plot`.
!
! @note
! `f` must point to a function. It takes the point `[x, y, z]` and
! returns a scalar.
! @endnote
!
! Changes:
!   - 2026-12-22: no longer crashes when it calls `f`. gfortran called
!     `f` without the array descriptor of the point (#1188).
!
! Examples
!
! - [test 3](|classes|VTKPlot/examples/Plot_test_3.F90)
!
! See also: [[VTKPlot_:vts_plot_x2y2f]], [[VTKPlot_:vts_surface_x1y1f]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x1y1f(obj, x, y, f, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! grid points along the x axis
    REAL(DFP), INTENT(IN) :: y(:)
    !! grid points along the y axis
    PROCEDURE(iface_SpaceFunction), POINTER :: f
    !! function to plot, called with the point `[x, y, 0]`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x1y1f
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot a function on a 2D structured grid given by x and y
!
! This routine evaluates `f` at each grid point, with `z = 0`. It writes
! the grid to a VTK structured grid file, with the values of `f` as
! point data named `f`.
!
! This is a specific form of the generic `Plot`.
!
! @note
! `f` must point to a function. It takes the point `[x, y, z]` and
! returns a scalar.
! @endnote
!
! Changes:
!   - 2026-12-22: no longer crashes when it calls `f`. gfortran called
!     `f` without the array descriptor of the point (#1188).
!
! Examples
!
! - [test 3](|classes|VTKPlot/examples/Plot_test_3.F90)
!
! See also: [[VTKPlot_:vts_plot_x1y1f]], [[VTKPlot_:vts_plot_x3y3z3f]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x2y2f(obj, x, y, f, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :)
    !! y coordinate of each grid point, same shape as `x`
    PROCEDURE(iface_SpaceFunction), POINTER :: f
    !! function to plot, called with the point `[x, y, 0]`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x2y2f
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot a function on a 3D structured grid given by x, y and z
!
! This routine evaluates `f` at each grid point. It writes the grid to a
! VTK structured grid file, with the values of `f` as point data named
! `f`.
!
! This is a specific form of the generic `Plot`.
!
! @note
! `f` must point to a function. It takes the point `[x, y, z]` and
! returns a scalar. `x`, `y` and `z` must have the same shape. A debug
! build checks both: it raises an error and writes no file.
! @endnote
!
! Changes:
!   - 2026-12-22: no longer crashes when it calls `f`. gfortran called
!     `f` without the array descriptor of the point (#1188).
!   - 2026-12-22: checks the input only in a debug build. After an error
!     it returns and writes no file; before, it went on (#1186).
!
! Examples
!
! - [test 3](|classes|VTKPlot/examples/Plot_test_3.F90)
! - [test 4](|classes|VTKPlot/examples/Plot_test_4.F90)
!
! See also: [[VTKPlot_:vts_plot_x2y2f]], [[VTKPlot_:vts_plot_x3y3z3]]

INTERFACE
  MODULE SUBROUTINE vts_plot_x3y3z3f(obj, x, y, z, f, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :, :)
    !! y coordinate of each grid point, same shape as `x`
    REAL(DFP), INTENT(IN) :: z(:, :, :)
    !! z coordinate of each grid point, same shape as `x`
    PROCEDURE(iface_SpaceFunction), POINTER :: f
    !! function to plot, called with the point `[x, y, z]`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_plot_x3y3z3f
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot the surface z = f(x, y) on a grid built from x and y
!
! This routine builds a mesh grid from `x` and `y`. It evaluates `f` at
! each grid point and uses the value as the `z` coordinate. It writes
! the resulting surface to a VTK structured grid file. The file has no
! point data.
!
! This is a specific form of the generic `Surface`.
!
! @note
! `f` must point to a function. It takes the point `[x, y, 0]` and
! returns a scalar.
! @endnote
!
! Changes:
!   - 2026-12-22: no longer crashes when it calls `f`. gfortran called
!     `f` without the array descriptor of the point (#1188).
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Surface_test_1.F90)
!
! See also: [[VTKPlot_:vts_plot_x1y1f]], [[VTKPlot_:vts_surface_x2y2f]]

INTERFACE
  MODULE SUBROUTINE vts_surface_x1y1f(obj, x, y, f, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:)
    !! grid points along the x axis
    REAL(DFP), INTENT(IN) :: y(:)
    !! grid points along the y axis
    PROCEDURE(iface_SpaceFunction), POINTER :: f
    !! function that gives the height, called with the point `[x, y, 0]`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_surface_x1y1f
END INTERFACE

!----------------------------------------------------------------------------
!                                                Plot@StructuredGridMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Plot the surface z = f(x, y) on a grid given by two 2D arrays
!
! This routine evaluates `f` at each grid point and uses the value as
! the `z` coordinate. The grid points are `(x(i, j), y(i, j))`. It writes
! the resulting surface to a VTK structured grid file. The file has no
! point data.
!
! This is a specific form of the generic `Surface`.
!
! @note
! `f` must point to a function. It takes the point `[x, y, 0]` and
! returns a scalar. `x` and `y` must have the same shape.
! @endnote
!
! Changes:
!   - 2026-12-22: no longer crashes when it calls `f`. gfortran called
!     `f` without the array descriptor of the point (#1188).
!   - 2026-12-22: calls `f` with `z = 0`, as the grid vector form does.
!     The third entry of the point was not set before (#1184).
!
! Examples
!
! - [test 1](|classes|VTKPlot/examples/Surface_test_1.F90)
! - [test 2](|classes|VTKPlot/examples/Surface_test_2.F90)
!
! See also: [[VTKPlot_:vts_surface_x1y1f]]

INTERFACE
  MODULE SUBROUTINE vts_surface_x2y2f(obj, x, y, f, filename)
    CLASS(VTKPlot_), INTENT(IN) :: obj
    !! the plot object
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! x coordinate of each grid point
    REAL(DFP), INTENT(IN) :: y(:, :)
    !! y coordinate of each grid point, same shape as `x`
    PROCEDURE(iface_SpaceFunction), POINTER :: f
    !! function that gives the height, called with the point `[x, y, 0]`
    CHARACTER(*), INTENT(IN) :: filename
    !! name of the output file; give it the extension `.vts`
  END SUBROUTINE vts_surface_x2y2f
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE VTKPlot_Class
