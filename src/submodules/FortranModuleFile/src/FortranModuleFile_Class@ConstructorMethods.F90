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

SUBMODULE(FortranModuleFile_Class) ConstructorMethods
#ifdef DEBUG_VER
USE ExceptionHandler_Class, ONLY: e
#endif
USE TxtFile_Class, ONLY: TxtFileDeallocate

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj_DeallocateData(obj)
CALL TxtFileDeallocate(obj, delete)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                             DeallocateData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DeallocateData
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_DeallocateData()"
#endif

TYPE(String) :: emptyStr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj_DeallocateUserTypes(obj)
CALL obj_DeallocateProcedures(obj)

obj%moduleName = ""
obj%moduleDir = ""
obj%moduleUsed = ""

! The assignment of a String without a value changes nothing, so a new
! MarkdownData_ cannot be assigned to md to empty it
emptyStr = ""
CALL obj%md%Initiate(frontmatter=emptyStr, content=emptyStr)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_DeallocateData

END SUBMODULE ConstructorMethods
