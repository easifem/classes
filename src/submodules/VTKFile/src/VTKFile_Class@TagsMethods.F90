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

SUBMODULE(VTKFile_Class) TagsMethods
USE penf, ONLY: str
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteRootTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteRootTag()"
LOGICAL(LGT) :: isok
#endif

TYPE(String) :: buffer
CHARACTER(100) :: ioerrmsg
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%isInitiated
CALL AssertError1(isok, myName, 'VTKFile is not initiated!')

isok = obj%isOpen()
CALL AssertError1(isok, myName, 'VTKFile is not open')

isok = obj%isWrite()
CALL AssertError1(isok, myName, 'VTKFile does not have write permission')
#endif

buffer = '<?xml version="1.0" encoding="UTF-8"?>'//CHAR_LF

IF (endian .EQ. endianL) THEN
  buffer = buffer//'<VTKFile type="'//TRIM(obj%DataStructureName)// &
  & '" version="1.0" byte_order="LittleEndian">'
ELSE
  buffer = buffer//'<VTKFile type="'//TRIM(obj%DataStructureName)// &
  & '" version="1.0" byte_order="BigEndian">'
END IF

WRITE (obj%unitNo, "(a)", iostat=ierr, iomsg=ioerrmsg) &
  & TRIM(buffer%chars())//CHAR_LF

obj%indent = 2

#ifdef DEBUG_VER
! ioerrmsg is defined only after an error
IF (ierr .NE. 0) THEN
  CALL AssertError1(.FALSE., myName, &
                    'Error while writing the header, iostat = '// &
                    TRIM(str(ierr, .TRUE.))// &
                    ' error msg :: '//TRIM(ioerrmsg))
END IF
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteRootTag

!----------------------------------------------------------------------------
!                                                      WriteDataStructureTag
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteDataStructureTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteDataStructureTag()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: tattr
TYPE(String) :: attrNames(4), attrValues(4)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tattr = 0

SELECT CASE (obj%DataStructureType)

! Structured
CASE (VTK_RectilinearGrid, VTK_StructuredGrid, VTK_ImageData)
  attrNames(1) = "WholeExtent"
  attrValues(1) = str(n=obj%WholeExtent, separator=CHAR_SPACE)
  tattr = 1

  IF (obj%DataStructureType .EQ. VTK_ImageData) THEN
    attrNames(2) = "Origin"
    attrNames(3) = "Spacing"
    attrValues(2) = real3_to_chars(obj%Origin)
    attrValues(3) = real3_to_chars(obj%SPACING)
    tattr = 3
  END IF

! Parallel Structured
CASE (PARALLEL_VTK_RectilinearGrid, PARALLEL_VTK_StructuredGrid, &
      PARALLEL_VTK_ImageData)
  attrNames(1) = "WholeExtent"
  attrValues(1) = str(n=obj%WholeExtent, separator=CHAR_SPACE)
  tattr = 1

  ! The class writes no ghost cells
  attrNames(2) = "GhostLevel"
  attrValues(2) = "0"
  tattr = 2

  IF (obj%DataStructureType .EQ. PARALLEL_VTK_ImageData) THEN
    attrNames(3) = "Origin"
    attrNames(4) = "Spacing"
    attrValues(3) = real3_to_chars(obj%Origin)
    attrValues(4) = real3_to_chars(obj%SPACING)
    tattr = 4
  END IF

! Parallel unstructured
CASE (PARALLEL_VTK_UnstructuredGrid, PARALLEL_VTK_PolyData)
  ! The class writes no ghost cells
  attrNames(1) = "GhostLevel"
  attrValues(1) = "0"
  tattr = 1
END SELECT

! Write the StartTag
IF (tattr .GT. 0) THEN
  CALL obj%writeStartTag( &
    & name=String(obj%DataStructureName), &
    & attrNames=attrNames(1:tattr), &
    & attrValues=attrValues(1:tattr))
ELSE
  CALL obj%writeStartTag(name=String(obj%DataStructureName))
END IF

! parallel data structure types
SELECT CASE (obj%DataStructureType)

! Parallel RectilinearGrid
CASE (PARALLEL_VTK_RectilinearGrid)

#ifdef DEBUG_VER
  isok = PRESENT(meshDataFormat)
  CALL AssertError1(isok, myName, &
                    'meshDataFormat should be present for '// &
                    TRIM(obj%DataStructureName))
  IF (.NOT. isok) THEN
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
  END IF
#endif

  ! Write <PCoordinates>
  CALL obj%WriteStartTag(name=String('PCoordinates'))

  CALL obj%WriteSelfClosingTag( &
    & name=String('PDataArray'), &
    & attrNames=[String('type')], &
    & attrValues=[String(TRIM(meshDataFormat))])

  CALL obj%WriteSelfClosingTag( &
    & name=String('PDataArray'), &
    & attrNames=[String('type')], &
    & attrValues=[String(TRIM(meshDataFormat))])

  CALL obj%WriteSelfClosingTag( &
    & name=String('PDataArray'), &
    & attrNames=[String('type')], &
    & attrValues=[String(TRIM(meshDataFormat))])

  CALL obj%WriteEndTag(name=String('PCoordinates'))

! PARALLEL StructuredGrid, PARALLEL UnstructuredGrid, PARALLEL PolyData
CASE (PARALLEL_VTK_StructuredGrid, PARALLEL_VTK_UnstructuredGrid, &
      PARALLEL_VTK_PolyData)

#ifdef DEBUG_VER
  isok = PRESENT(meshDataFormat)
  CALL AssertError1(isok, myName, &
                    'meshDataFormat should be present for '// &
                    TRIM(obj%DataStructureName))
  IF (.NOT. isok) THEN
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
    RETURN
  END IF
#endif

  CALL obj%WriteStartTag(name=String('PPoints'))
  CALL obj%WriteSelfClosingTag(  &
    & name=String('PDataArray'), &
    & attrNames=[String('type'), String('NumberOfComponents'), &
    & String('Name')], &
    & attrValues=[String(TRIM(meshDataFormat)), &
    & String('3'), String('Points')])
  CALL obj%WriteEndTag(name=String('PPoints'))
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
  & '[END] ')
#endif

CONTAINS

! Three reals as text, separated by one blank
FUNCTION real3_to_chars(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(3)
  !! values to convert
  CHARACTER(:), ALLOCATABLE :: ans
  !! text without leading or trailing blanks

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "real3_to_chars()"

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ans = TRIM(ADJUSTL(str(x(1), .TRUE.)))//CHAR_SPACE// &
        TRIM(ADJUSTL(str(x(2), .TRUE.)))//CHAR_SPACE// &
        TRIM(ADJUSTL(str(x(3), .TRUE.)))

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END FUNCTION real3_to_chars

END PROCEDURE VTKFile_WriteDataStructureTag

!----------------------------------------------------------------------------
!                                                             WriteStartTag
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteStartTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteStartTag()"
#endif

TYPE(XMLTag_) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL tag%set(name=name, attrNames=attrNames, attrValues=attrValues, &
             Indent=obj%Indent)
CALL tag%WRITE(unitNo=obj%unitNo, isIndented=.TRUE., endRecord=CHAR_LF, &
               onlyStart=.TRUE.)
obj%Indent = obj%Indent + 2
CALL tag%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteStartTag

!----------------------------------------------------------------------------
!                                                              WriteEndTag
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteEndTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteEndTag()"
#endif

TYPE(XMLTag_) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! WriteStartTag added 2 after it wrote the start tag
obj%indent = MAX(obj%indent - 2_I4B, 0_I4B)
CALL tag%set(name=name, indent=obj%indent)
CALL tag%WRITE(unitNo=obj%unitNo, isIndented=.TRUE., endRecord=CHAR_LF, &
               onlyEnd=.TRUE.)
CALL tag%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteEndTag

!----------------------------------------------------------------------------
!                                                       WriteSelfClosingTag
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteSelfClosingTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteSelfClosingTag()"
#endif

TYPE(XMLTag_) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL tag%set(name=name, attrNames=attrNames, attrValues=attrValues, &
             indent=obj%Indent, isSelfClosing=.TRUE.)
CALL tag%WRITE(unitNo=obj%unitNo, isIndented=.TRUE., endRecord=CHAR_LF)
CALL tag%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteSelfClosingTag

!----------------------------------------------------------------------------
!                                                                   WriteTag
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteTag
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteTag()"
#endif

TYPE(XMLTag_) :: tag

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL tag%set(name=name, attrNames=attrNames, attrValues=attrValues, &
             content=content, Indent=obj%Indent)
CALL tag%WRITE(unitNo=obj%unitNo, isIndented=.TRUE., &
               isContentIndented=.TRUE., endRecord=CHAR_LF)
CALL tag%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteTag

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TagsMethods
