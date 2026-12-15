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

MODULE EngineOpt_Class
IMPLICIT NONE

PRIVATE
PUBLIC :: EngineOpt_, TypeEngineOpt

!-------------------------------------------------------------------------------
!                                                                  EngineOpt_
!-------------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary: Names of the engines
!
! `EngineOpt_` holds the names of the engines as character constants.
! Use these names instead of typing the strings.
!
! @note
! [[EngineFactory]] creates only `native_serial` and `lis_omp` for now.
! The other names are for future engines.
! @endnote
!
! Use the parameter `TypeEngineOpt` to read the names, for example
! `TypeEngineOpt%native_serial`.
!
! Examples
!
! - [test 1](|classes|Engine/examples/EngineFactory_test_1.F90)
! - [test 2](|classes|Engine/examples/EngineFactory_test_2.F90)
!
! See also: [[EngineFactory]]

TYPE :: EngineOpt_
  CHARACTER(13) :: native_serial = "NATIVE_SERIAL"
  !! native serial engine
  CHARACTER(10) :: native_omp = "NATIVE_OMP"
  !! native engine with OpenMP; reserved, not available yet
  CHARACTER(10) :: native_mpi = "NATIVE_MPI"
  !! native engine with MPI; reserved, not available yet
  CHARACTER(7) :: lis_omp = "LIS_OMP"
  !! LIS engine with OpenMP
  CHARACTER(7) :: lis_mpi = "LIS_MPI"
  !! LIS engine with MPI; reserved, not available yet
  CHARACTER(9) :: petsc_omp = "PETSC_OMP"
  !! PETSc engine with OpenMP; reserved, not available yet
  CHARACTER(9) :: petsc_mpi = "PETSC_MPI"
  !! PETSc engine with MPI; reserved, not available yet
END TYPE EngineOpt_

TYPE(EngineOpt_), PARAMETER :: TypeEngineOpt = EngineOpt_()
!! constant that holds the engine names, see [[EngineOpt_]]

END MODULE EngineOpt_Class
