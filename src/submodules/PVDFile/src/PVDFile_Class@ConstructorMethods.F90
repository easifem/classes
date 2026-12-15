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

SUBMODULE(PVDFile_Class) ConstructorMethods
USE InputUtility, ONLY: Input
USE XMLFile_Class, ONLY: xmlFile_Close
USE XMLFile_Class, ONLY: xmlFile_Deallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "PVDFile_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            InitiatePVDFile
!----------------------------------------------------------------------------

MODULE PROCEDURE InitiatePVDFile
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "InitiatePVDFile()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(.NOT. obj%isInitiated, myName, &
                  'PVDFile is already initiated, call Deallocate() first')
#endif

obj%attrNames(1) = "part"
obj%attrNames(2) = "group"
obj%attrNames(3) = "timestep"
obj%attrNames(4) = "file"

CALL obj%Initiate(filename=filename, &
                  mode=Input(option=mode, default="NEW"))
CALL obj%OPEN()

CALL obj%WriteRootTag()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE InitiatePVDFile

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

CALL xmlFile_Deallocate(obj, delete)
obj%indent = 0
obj%attrNames = String("")

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Final()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                                      Close
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Close
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Close()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%IsOpen()) THEN
  CALL obj%WriteEndTag(name=String("Collection"))
  CALL obj%WriteEndTag(name=String("VTKFile"))
  CALL xmlFile_Close(obj)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Close

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
