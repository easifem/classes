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

SUBMODULE(VTKFile_Class) PointsMethods
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                WritePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WritePoints_1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WritePoints_1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (obj%DataStructureType)

! Rectilinear Grid
CASE (VTK_RectilinearGrid)
  CALL obj%WriteStartTag(name=String('Coordinates'))
  CALL obj%WriteDataArray(name=String('X'), x=x)
  CALL obj%WriteDataArray(name=String('Y'), x=y)
  CALL obj%WriteDataArray(name=String('Z'), x=z)
  CALL obj%WriteEndTag(name=String('Coordinates'))

! Structured Grid, Unstructured Grid, PolyData
CASE (VTK_StructuredGrid, VTK_UnstructuredGrid, VTK_PolyData)
  CALL obj%WriteStartTag(name=String('Points'))
  CALL obj%WriteDataArray(name=String('Points'), x=x, y=y, z=z)
  CALL obj%WriteEndTag(name=String('Points'))

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(.FALSE., myName, &
                    'No case found for DataStructureType '// &
                    TRIM(obj%DataStructureName))
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WritePoints_1

!----------------------------------------------------------------------------
!                                                                WritePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WritePoints_2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WritePoints_2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (obj%DataStructureType)

! Rectilinear Grid
CASE (VTK_RectilinearGrid)
  CALL obj%WriteStartTag(name=String('Coordinates'))
  CALL obj%WriteDataArray(name=String('X'), x=x)
  CALL obj%WriteDataArray(name=String('Y'), x=y)
  CALL obj%WriteDataArray(name=String('Z'), x=z)
  CALL obj%WriteEndTag(name=String('Coordinates'))

! Structured Grid, Unstructured Grid, PolyData
CASE (VTK_StructuredGrid, VTK_UnstructuredGrid, VTK_PolyData)
  CALL obj%WriteStartTag(name=String('Points'))
  CALL obj%WriteDataArray(name=String('Points'), x=x, y=y, z=z)
  CALL obj%WriteEndTag(name=String('Points'))

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(.FALSE., myName, &
                    'No case found for DataStructureType '// &
                    TRIM(obj%DataStructureName))
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WritePoints_2

!----------------------------------------------------------------------------
!                                                                WritePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WritePoints_3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WritePoints_3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (obj%DataStructureType)

CASE (VTK_RectilinearGrid)
  CALL obj%WriteStartTag(name=String('Coordinates'))
  CALL obj%WriteDataArray(name=String('X'), x=x(1, :))
  CALL obj%WriteDataArray(name=String('Y'), x=x(2, :))
  CALL obj%WriteDataArray(name=String('Z'), x=x(3, :))
  CALL obj%WriteEndTag(name=String('Coordinates'))

CASE (VTK_StructuredGrid, VTK_UnstructuredGrid, VTK_PolyData)
  CALL obj%WriteStartTag(name=String('Points'))
  CALL obj%WriteDataArray(name=String('Points'), x=x)
  CALL obj%WriteEndTag(name=String('Points'))

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(.FALSE., myName, &
                    'No case found for DataStructureType '// &
                    TRIM(obj%DataStructureName))
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WritePoints_3

!----------------------------------------------------------------------------
!                                                                WritePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WritePoints_4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WritePoints_4()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (obj%DataStructureType)

CASE (VTK_RectilinearGrid)
  CALL obj%WriteStartTag(name=String('Coordinates'))
  CALL obj%WriteDataArray(name=String('X'), x=x(1, :))
  CALL obj%WriteDataArray(name=String('Y'), x=x(2, :))
  CALL obj%WriteDataArray(name=String('Z'), x=x(3, :))
  CALL obj%WriteEndTag(name=String('Coordinates'))

CASE (VTK_StructuredGrid, VTK_UnstructuredGrid, VTK_PolyData)
  CALL obj%WriteStartTag(name=String('Points'))
  CALL obj%WriteDataArray(name=String('Points'), x=x)
  CALL obj%WriteEndTag(name=String('Points'))

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(.FALSE., myName, &
                    'No case found for DataStructureType '// &
                    TRIM(obj%DataStructureName))
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WritePoints_4

!----------------------------------------------------------------------------
!                                                                WritePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WritePoints_5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WritePoints_5()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (obj%DataStructureType)

CASE (VTK_StructuredGrid, VTK_UnstructuredGrid, VTK_PolyData)
  CALL obj%WriteStartTag(name=String('Points'))
  CALL obj%WriteDataArray(name=String('Points'), x=x, y=y, z=z)
  CALL obj%WriteEndTag(name=String('Points'))

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(.FALSE., myName, &
                    'No case found for DataStructureType '// &
                    TRIM(obj%DataStructureName))
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WritePoints_5

!----------------------------------------------------------------------------
!                                                                WritePoints
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WritePoints_6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WritePoints_6()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (obj%DataStructureType)

CASE (VTK_StructuredGrid, VTK_UnstructuredGrid, VTK_PolyData)
  CALL obj%WriteStartTag(name=String('Points'))
  CALL obj%WriteDataArray(name=String('Points'), x=x, y=y, z=z)
  CALL obj%WriteEndTag(name=String('Points'))

#ifdef DEBUG_VER
CASE DEFAULT
  CALL AssertError1(.FALSE., myName, &
                    'No case found for DataStructureType '// &
                    TRIM(obj%DataStructureName))
#endif
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WritePoints_6

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE PointsMethods
