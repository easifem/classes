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

MODULE AbstractPlot_Class
USE GlobalData
USE ExceptionHandler_Class, ONLY: e
USE ParameterList, ONLY: ParameterList_
IMPLICIT NONE
PRIVATE
PUBLIC :: AbstractPlot_
PUBLIC :: AbstractPlotPointer_

CHARACTER(*), PARAMETER :: modName = "AbstractPlot_Class"
INTEGER(I4B), PUBLIC, PARAMETER :: PLOT_ENGINE_PLPLOT = 1
!! plot engine id for PLplot
INTEGER(I4B), PUBLIC, PARAMETER :: PLOT_ENGINE_GNUPLOT = 2
!! plot engine id for gnuplot
INTEGER(I4B), PUBLIC, PARAMETER :: PLOT_ENGINE_MATPLOTLIB = 3
!! plot engine id for matplotlib
INTEGER(I4B), PUBLIC, PARAMETER :: PLOT_ENGINE_VTK = 4
!! plot engine id for VTK; the default of `AbstractPlot_`
INTEGER(I4B), PUBLIC, PARAMETER :: PLOT_ENGINE_GMSH = 5
!! plot engine id for Gmsh
INTEGER(I4B), PUBLIC, PARAMETER :: PLOT_ENGINE_PYPLOT = 6
!! plot engine id for pyplot
CHARACTER(*), PUBLIC, PARAMETER, DIMENSION(6) :: PLOT_ENGINE_NAME = &
  & [ &
  & "PLPLOT    ", &
  & "GNUPLOT   ", &
  & "MATPLOTLIB", &
  & "VTK       ", &
  & "GMSH      ", &
  & "PYPLOT    " &
  & ]
!! names of the plot engines, indexed by the `PLOT_ENGINE_*` ids.
!! Blanks pad each name to 10 characters; use `TRIM`.

!----------------------------------------------------------------------------
!                                                              AbstractPlot_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Abstract base type for plotting classes.
!
! This type holds the plot engine and declares the methods that every
! plot class offers. Child types such as `VTKPlot_` extend it.
! `Initiate` and `Display` are deferred: every child type implements
! them, or it does not compile. `DEALLOCATE` sets `plotEngine` back to
! `PLOT_ENGINE_VTK`; a child type may override it.
!
! Changes:
!   - 2026-12-22: `Initiate` and `Display` are deferred and
!     `DEALLOCATE` resets `plotEngine`. Before, all three were stubs
!     that raised the error "NOT IMPLEMENTED" at run time (#1150).
!
! Examples
!
! - [test 1](|classes|AbstractPlot/examples/Initiate_test_1.F90)
!
! See also: [[AbstractPlotPointer_]]

TYPE, ABSTRACT :: AbstractPlot_
  INTEGER(I4B) :: plotEngine = PLOT_ENGINE_VTK
  !! the plot engine; one of the `PLOT_ENGINE_*` parameters
CONTAINS
  PRIVATE
  PROCEDURE(plot_Initiate), DEFERRED, PUBLIC, PASS(obj) :: Initiate
  !! initiates the plotting engine; every child type implements it
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => plot_Deallocate
  !! frees the data stored in the plot
  PROCEDURE(plot_Display), DEFERRED, PUBLIC, PASS(obj) :: Display
  !! prints the content of the plot; every child type implements it
END TYPE AbstractPlot_

!----------------------------------------------------------------------------
!                                                        AbstractPlotPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Holds a pointer to an [[AbstractPlot_]] object.
!
! Use it to build arrays of plot pointers.

TYPE :: AbstractPlotPointer_
  CLASS(AbstractPlot_), POINTER :: ptr => NULL()
  !! pointer to the plot object; null by default
END TYPE AbstractPlotPointer_

!----------------------------------------------------------------------------
!                                                                    Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Initiates the plotting engine.
!
! Interface of the deferred binding `Initiate`. A child type
! implements it to set up its own engine, for example to set
! `plotEngine`.
!
! Changes:
!   - 2026-12-22: abstract interface of a deferred binding. Before, a
!     stub that raised the error "NOT IMPLEMENTED" (#1150).
!
! Examples
!
! - [test 1](|classes|AbstractPlot/examples/Initiate_test_1.F90)
!
! See also: [[plot_Deallocate]], [[plot_Display]]

ABSTRACT INTERFACE
  SUBROUTINE plot_Initiate(obj, param)
    IMPORT :: AbstractPlot_, ParameterList_
    CLASS(AbstractPlot_), INTENT(INOUT) :: obj
    !! the plot object
    TYPE(ParameterList_), OPTIONAL, INTENT(IN) :: param
    !! options for the engine
  END SUBROUTINE plot_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Frees the data stored in the plot.
!
! Sets `plotEngine` back to its default, `PLOT_ENGINE_VTK`.
! A child type that stores more data overrides it to release that
! data too.
!
! Changes:
!   - 2026-12-22: resets `plotEngine`. Before, a stub that raised the
!     error "NOT IMPLEMENTED" (#1150).
!
! Examples
!
! - [test 1](|classes|AbstractPlot/examples/Deallocate_test_1.F90)
!
! See also: [[plot_Initiate]]

INTERFACE
  MODULE SUBROUTINE plot_Deallocate(obj)
    CLASS(AbstractPlot_), INTENT(INOUT) :: obj
    !! the plot object
  END SUBROUTINE plot_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-06
! summary: Prints the content of the plot.
!
! Interface of the deferred binding `Display`. A child type
! implements it to print its own data.
!
! Changes:
!   - 2026-12-22: abstract interface of a deferred binding. Before, a
!     stub that raised the error "NOT IMPLEMENTED" (#1150).
!
! Examples
!
! - [test 1](|classes|AbstractPlot/examples/Display_test_1.F90)
!
! See also: [[plot_Initiate]]

ABSTRACT INTERFACE
  SUBROUTINE plot_Display(obj, msg, unitno)
    IMPORT :: AbstractPlot_, I4B
    CLASS(AbstractPlot_), INTENT(IN) :: obj
    !! the plot object
    CHARACTER(*), INTENT(IN) :: msg
    !! a title printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file
  END SUBROUTINE plot_Display
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractPlot_Class
