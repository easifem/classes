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

SUBMODULE(XMLTag_Class) ConstructorMethods
USE BaseMethod
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "XMLTag_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlTag_Initiate()"
#endif
CHARACTER(LEN=*), PARAMETER :: blanks = &
  CHAR_SPACE//CHAR_TAB//CHAR_LF//CHAR_CR
INTEGER(I4B) :: tChild, ichild, ierr, ierrEnd, contentStart, contentEnd
INTEGER(I4B), ALLOCATABLE :: childTags(:, :)
TYPE(String) :: startTagName, endTagName, tmpStr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (iTag(3, tagStart) .EQ. EMPTY_ELEMENT_TAG) THEN
  !> Empty Element
  IF (tagEnd .EQ. tagStart) THEN
    !Get obj%name
    CALL getTagName( &
      & chars=cachedFile(iTag(1, tagStart):iTag(2, tagStart)), &
      & ierr=ierr, tagname=obj%name)
    !Process the attributes
    CALL ConvertCharArrayToStr( &
      & chars=cachedFile(iTag(1, tagStart):iTag(2, tagStart)), &
      & strobj=tmpStr)
    CALL parseTagAttributes( &
      & chars=TRIM(tmpStr%chars()), &
      & tAttributes=obj%tAttributes, &
      & attrNames=obj%attrNames, &
      & attrValues=obj%attrValues, &
      & ierr=ierr)
#ifdef DEBUG_VER
    IF (ierr .NE. 0) THEN
      CALL e%RaiseError(modName//'::'//myName//" - "// &
      & 'Some error has occured while parsing tag attributes')
    END IF
  ELSE
    CALL e%RaiseError(modName//'::'//myName//" - "// &
      & 'Some error has occured while parsing tag attributes')
#endif
  END IF

ELSEIF (iTag(3, tagStart) .EQ. START_TAG) THEN
  !Start/End Tagged Element
  IF (tagEnd > tagStart) THEN
    IF (iTag(3, tagEnd) .EQ. END_TAG) THEN
      !Verify matching element names
      CALL getTagName( &
        & chars=cachedFile(iTag(1, tagStart):iTag(2, tagStart)), &
        & ierr=ierr, tagname=startTagName)
      CALL getTagName( &
        & chars=cachedFile(iTag(1, tagEnd):iTag(2, tagEnd)), &
        ierr=ierrEnd, tagname=endTagName)
      IF (ierr .EQ. 0 .AND. ierrEnd .EQ. 0 .AND. &
          startTagName .EQ. endTagName) THEN
        !Store the name
        obj%name = startTagName
        !Process attributes
        CALL ConvertCharArrayToStr( &
          & chars=cachedFile(iTag(1, tagStart):iTag(2, tagStart)), &
          & strobj=tmpStr)
        CALL parseTagAttributes( &
          & chars=trim(tmpStr%chars()), &
          & tAttributes=obj%tAttributes, &
          & attrNames=obj%attrNames, &
          & attrValues=obj%attrValues, ierr=ierr)
#ifdef DEBUG_VER
        IF (ierr .NE. 0) THEN
          CALL e%RaiseError(modName//'::'//myName//" - "// &
            & 'Some error has occured while parsing tag attributes')
        END IF
#endif
        !Determine the number of children
        CALL getChildTagInfo(tagStart=tagStart, tagEnd=tagEnd, &
          & iTag=iTag, tChild=tChild, childTags=childTags, ierr=ierr)
        IF (tChild > 0) THEN
          !Process the children if any
          ALLOCATE (obj%children(tChild))
          DO iChild = 1, tChild
            !Find the tag begin and end for the child
            CALL obj%children(ichild)%Initiate(cachedFile=cachedFile, &
              & iTag=iTag, tagStart=childTags(1, iChild), &
              & tagEnd=childTags(2, iChild))
            SELECT TYPE (xmle => obj)
            TYPE IS (XMLTag_); obj%children(ichild)%parent => xmle
            END SELECT
          END DO
        ELSE
          !Store Content, without the blanks around it
          contentStart = iTag(2, tagStart) + 1
          contentEnd = iTag(1, tagEnd) - 1
          skipLeading: DO WHILE (contentStart .LE. contentEnd)
            IF (INDEX(blanks, cachedFile(contentStart)) .EQ. 0) THEN
              EXIT skipLeading
            END IF
            contentStart = contentStart + 1
          END DO skipLeading
          skipTrailing: DO WHILE (contentEnd .GE. contentStart)
            IF (INDEX(blanks, cachedFile(contentEnd)) .EQ. 0) THEN
              EXIT skipTrailing
            END IF
            contentEnd = contentEnd - 1
          END DO skipTrailing
          CALL ConvertCharArrayToStr( &
            chars=cachedFile(contentStart:contentEnd), strobj=obj%content)
        END IF
#ifdef DEBUG_VER
      ELSE
        CALL e%RaiseError(modName//'::'//myName//" - "// &
          & 'The start tag and the end tag have different or bad names')
#endif
      END IF
#ifdef DEBUG_VER
    ELSE
      CALL e%RaiseError(modName//'::'//myName//" - "// &
        & 'Some error has occured')
#endif
    END IF
#ifdef DEBUG_VER
  ELSE
    CALL e%RaiseError(modName//'::'//myName//" - "// &
      & 'Some error has occured')
#endif
  END IF
#ifdef DEBUG_VER
ELSE
  CALL e%RaiseError(modName//'::'//myName//" - "// &
    & 'Some error has occured')
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlTag_Initiate

!----------------------------------------------------------------------------
!                                                         Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlTag_Deallocate()"
#endif
INTEGER(I4B) :: i

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

!>
obj%name = ''
obj%content = ''
IF (obj%tAttributes > 0) THEN
  DO i = obj%tAttributes, 1, -1
    obj%attrNames(i) = ''
    obj%attrValues(i) = ''
  END DO
  IF (ALLOCATED(obj%attrNames)) DEALLOCATE (obj%attrNames)
  IF (ALLOCATED(obj%attrValues)) DEALLOCATE (obj%attrValues)
END IF
!>
IF (ASSOCIATED(obj%children)) THEN
  DO i = SIZE(obj%children), 1, -1
    CALL obj%children(i)%Deallocate()
  END DO
  DEALLOCATE (obj%children)
END IF
NULLIFY (obj%parent)
obj%tAttributes = 0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlTag_Deallocate

!----------------------------------------------------------------------------
!                                                                 Final
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_Final
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlTag_Final()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%Deallocate()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlTag_Final

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ConstructorMethods
