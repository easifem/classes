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

SUBMODULE(PVDFile_Class) TagsMethods
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: CHAR_LF
USE InputUtility, ONLY: Input
USE PENF, ONLY: endian
USE PENF, ONLY: endianB
USE XMLTag_Class, ONLY: XMLTag_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "PVDFile_Class"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                               WriteRootTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteRootTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteRootTag()"
#endif
CHARACTER(:), ALLOCATABLE :: byteOrder
CHARACTER(256) :: iomsg
INTEGER(I4B) :: iostat

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated, myName, 'PVDFile is not initiated')
CALL AssertError1(obj%IsOpen(), myName, 'PVDFile is not open')
CALL AssertError1(obj%IsWrite(), myName, &
                  'PVDFile does not have write permission')
#endif

byteOrder = "LittleEndian"
IF (endian .EQ. endianB) byteOrder = "BigEndian"

iomsg = ""
WRITE (obj%unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) &
  '<?xml version="1.0" encoding="UTF-8"?>'//CHAR_LF// &
  '<VTKFile type="Collection" version="1.0" byte_order="'// &
  byteOrder//'">'//CHAR_LF

#ifdef DEBUG_VER
CALL AssertError1(iostat .EQ. 0, myName, &
                  'Error while writing the header, iostat = '// &
                  ToString(iostat)//', iomsg = '//TRIM(iomsg))
#endif

obj%indent = 2
CALL obj%WriteStartTag(name=String("Collection"))

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteRootTag

!----------------------------------------------------------------------------
!                                                            WriteDataSetTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteDataSetTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteDataSetTag()"
#endif
TYPE(String) :: attrValues(4)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(obj%isInitiated, myName, 'PVDFile is not initiated')
CALL AssertError1(obj%IsOpen(), myName, 'PVDFile is not open')
CALL AssertError1(obj%IsWrite(), myName, &
                  'PVDFile does not have write permission')
#endif

attrValues(1) = ToString(Input(option=part, default=0_I4B))
attrValues(2) = Input(option=group, default="")
attrValues(3) = ToString(currentTime)
attrValues(4) = filename

CALL obj%WriteSelfClosingTag(name=String("DataSet"), &
                             attrNames=obj%attrNames, &
                             attrValues=attrValues)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteDataSetTag

!----------------------------------------------------------------------------
!                                                              WriteStartTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteStartTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteStartTag()"
#endif
TYPE(XMLTag_) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL tag%Set(name=name, attrNames=attrNames, attrValues=attrValues, &
             indent=obj%indent)
CALL tag%WRITE(unitNo=obj%unitNo, isIndented=.TRUE., endRecord=CHAR_LF, &
               onlyStart=.TRUE.)
obj%indent = obj%indent + 2
CALL tag%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteStartTag

!----------------------------------------------------------------------------
!                                                                WriteEndTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteEndTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteEndTag()"
#endif
TYPE(XMLTag_) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%indent = MAX(obj%indent - 2_I4B, 0_I4B)
CALL tag%Set(name=name, indent=obj%indent)
CALL tag%WRITE(unitNo=obj%unitNo, isIndented=.TRUE., endRecord=CHAR_LF, &
               onlyEnd=.TRUE.)
CALL tag%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteEndTag

!----------------------------------------------------------------------------
!                                                        WriteSelfClosingTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteSelfClosingTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteSelfClosingTag()"
#endif
TYPE(XMLTag_) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL tag%Set(name=name, attrNames=attrNames, attrValues=attrValues, &
             indent=obj%indent, isSelfClosing=.TRUE.)
CALL tag%WRITE(unitNo=obj%unitNo, isIndented=.TRUE., endRecord=CHAR_LF)
CALL tag%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteSelfClosingTag

!----------------------------------------------------------------------------
!                                                                   WriteTag
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_WriteTag()"
#endif
TYPE(XMLTag_) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL tag%Set(name=name, attrNames=attrNames, attrValues=attrValues, &
             content=content, indent=obj%indent)
CALL tag%WRITE(unitNo=obj%unitNo, isIndented=.TRUE., &
               isContentIndented=.TRUE., endRecord=CHAR_LF)
CALL tag%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_WriteTag

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TagsMethods
