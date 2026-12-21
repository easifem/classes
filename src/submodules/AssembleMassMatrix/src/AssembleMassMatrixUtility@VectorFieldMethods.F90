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

SUBMODULE(AssembleMassMatrixUtility) VectorFieldMethods
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "AssembleMassMatrixUtility@VectorFieldMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                              VectorFieldAssembleMassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorFieldAssembleMassMatrix1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorFieldAssembleMassMatrix1()"
#endif

INTEGER(I4B) :: spaceCompo(1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

spaceCompo = nodeField%GetSpaceCompo(1)

CALL AssembleMassMatrix_( &
  tanmat=tanmat, nodeField=nodeField, spaceCompo=spaceCompo(1), &
  reset=reset, scale=scale, massDensityField=massDensityField)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VectorFieldAssembleMassMatrix1

!----------------------------------------------------------------------------
!                                              VectorFieldAssembleMassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorFieldAssembleMassMatrix2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorFieldAssembleMassMatrix2()"
#endif

INTEGER(I4B) :: spaceCompo(1)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

spaceCompo = nodeField%GetSpaceCompo(1)

CALL AssembleMassMatrix_( &
  tanmat=tanmat, nodeField=nodeField, spaceCompo=spaceCompo(1), &
  reset=reset, scale=scale)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VectorFieldAssembleMassMatrix2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE VectorFieldMethods
