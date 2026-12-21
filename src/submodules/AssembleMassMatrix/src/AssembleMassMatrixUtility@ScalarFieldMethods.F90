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

SUBMODULE(AssembleMassMatrixUtility) ScalarFieldMethods
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "AssembleMassMatrixUtility@ScalarFieldMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                              ScalarFieldAssembleMassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE ScalarFieldAssembleMassMatrix1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ScalarFieldAssembleMassMatrix1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AssembleMassMatrix_( &
  tanmat=tanmat, nodeField=nodeField, spaceCompo=math%one_i, &
  reset=reset, scale=scale, massDensityField=massDensityField)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE ScalarFieldAssembleMassMatrix1

!----------------------------------------------------------------------------
!                                              ScalarFieldAssembleMassMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE ScalarFieldAssembleMassMatrix2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ScalarFieldAssembleMassMatrix2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AssembleMassMatrix_( &
  tanmat=tanmat, nodeField=nodeField, spaceCompo=math%one_i, &
  reset=reset, scale=scale)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE ScalarFieldAssembleMassMatrix2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ScalarFieldMethods
