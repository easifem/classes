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

!> authors: Vikas Sharma, Ph. D.
! date: 26 Aug 2021
! summary: This modules is a factory for linear solvers

SUBMODULE(LinSolverFactory) Methods
USE ExceptionHandler_Class, ONLY: e
USE LinSolver_Class, ONLY: LinSolver_
USE LinSolverLis_Class, ONLY: LinSolverLis_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: modName = "LinSolverFactory@Methods.F90"

CONTAINS

!----------------------------------------------------------------------------
!                                                          LinearSolverFactory
!----------------------------------------------------------------------------

MODULE PROCEDURE LinearSolverFactory
CHARACTER(*), PARAMETER :: myName = "LinearSolverFactory()"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (engine)

CASE ("NATIVE_SERIAL")
  ALLOCATE (LinSolver_ :: ans)

CASE ("LIS_OMP")
  ALLOCATE (LinSolverLis_ :: ans)

CASE DEFAULT
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    'No case found for given engine')

END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE LinearSolverFactory

END SUBMODULE Methods
