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

SUBMODULE(XMLTag_Class) GetMethods
USE BaseMethod
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "XMLTag_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE getTagName
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "getTagName()"
#endif
  CHARACTER( LEN=3 ) :: xml
  INTEGER( I4B ) :: nchar,istp,inamechar,i,charval,istt
  INTEGER(I4B) :: nend

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  !> main program
  tagname=''
  nchar=SIZE(chars)
  IF( chars(1) .EQ. '<' .AND. chars(nchar) .EQ. '>' ) THEN
    istt=2
    IF(chars(2) .EQ. CHAR_FSLASH) istt=3
      !! This is an endtag
    ! The name ends before ">", or before "/>" in an empty element
    nend=nchar-1
    IF(istt .EQ. 2 .AND. chars(nend) .EQ. CHAR_FSLASH) nend=nend-1
    inamechar=IACHAR(chars(istt))
    IF(inamechar .EQ. 58 .OR. inamechar .EQ. 95 .OR. &
        (64 < inamechar .AND. inamechar < 91) .OR. &
        (96 < inamechar .AND. inamechar < 123)) THEN
      IF(nchar-istt > 2) THEN
        xml(1:1)=chars(istt)
        xml(2:2)=chars(istt+1)
        xml(3:3)=chars(istt+2)
        CALL toUpperCase(xml)
        IF(xml .EQ. 'XML') THEN
#ifdef DEBUG_VER
          CALL e%RaiseError(modName//'::'//myName// " - "// &
            & ' Names cannot start with XML')
#endif
          ierr=-4
#ifdef DEBUG_VER
          CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                                  '[END] ')
#endif
          RETURN
        END IF
      ENDIF
      istp=0
      DO i=istt,nend
        IF(ANY(chars(i) .EQ. [CHAR_LF,CHAR_CR,CHAR_SPACE,CHAR_TAB] )) THEN
          istp=i-1
          EXIT
        ENDIF
        charval=IACHAR(chars(i))
        !Check that the character is valid in a name:
        !"-" (45), "." (46), "_" (95), letters, digits and ":" (58)
        IF(.NOT.(charval .EQ. 45 .OR. charval .EQ. 46 .OR. &
          & charval .EQ. 95 .OR. &
          & (64 .LT. charval .AND. charval .LT. 91) .OR. &
          & (96 .LT. charval .AND. charval .LT. 123) .OR. &
          & (47 .LT. charval .AND. charval .LT. 59))) THEN
          istp=-1
          EXIT
        ENDIF
      END DO
      IF(istp .EQ. 0) istp=nend
      IF(istp .GT. 0) THEN
        CALL ConvertCharArrayToStr(chars=chars(istt:istp), strobj=tagname)
        ierr=0
      ELSE
#ifdef DEBUG_VER
        CALL e%RaiseError(modName//'::'//myName// " - "// &
          & 'Illegal character in tag name')
#endif
        ierr=-3
      ENDIF
    ELSE
#ifdef DEBUG_VER
      CALL e%RaiseError(modName//'::'//myName// " - "// &
        & 'Illegal first character of tag name')
#endif
      ierr=-2
    ENDIF
  ELSE
#ifdef DEBUG_VER
    CALL e%RaiseError(modName//'::'//myName// " - "// &
        & 'Bad tag')
#endif
    ierr=-1 !Bad Tag
  ENDIF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END PROCEDURE getTagName

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE ConvertCharArrayToStr
  CHARACTER(LEN=SIZE(chars)) :: tmpChar
  INTEGER( I4B ) :: i
  DO i=1,SIZE(chars)
    tmpChar(i:i)=chars(i)
  ENDDO
  strobj=tmpChar
END PROCEDURE ConvertCharArrayToStr

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE parseTagAttributes
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "parseTagAttributes()"
#endif
  CHARACTER( LEN=1 ) :: quote
  CHARACTER( LEN=LEN(chars) ) :: startTag
  CHARACTER(LEN=*), PARAMETER :: blanks = &
    CHAR_SPACE//CHAR_TAB//CHAR_LF//CHAR_CR
  INTEGER(I4B) :: ic,i,nchars,ieq,namestt,namestp,valstt,valstp
  INTEGER(I4B), ALLOCATABLE :: loc(:,:)
    !! first and last position of each name (rows 1, 2) and value (3, 4)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  !Initialize return arguments
  ierr=0
  tAttributes=0
  IF( ALLOCATED( attrNames ) ) DEALLOCATE( attrNames )
  IF( ALLOCATED( attrValues ) ) DEALLOCATE( attrValues )
  !Copy input arg to temporary
  startTag=chars
  startTag=ADJUSTL(startTag)
  nchars=LEN_TRIM(startTag)
  !>
  IF(startTag(1:1) .EQ. '<' .AND. startTag(nchars:nchars) .EQ. '>') THEN
    !Make sure this is not an end tag or comment
    IF(startTag(1:2) .NE. '<!') THEN
      !Scan the tag once, one attribute per step. Each step starts after
      !the closing quote of the previous value, so a '=' inside a value is
      !never taken as a new attribute. The last character is '>', so the
      !positions after a '=' or a quote stay inside the tag.
      ALLOCATE(loc(4,nchars))
      ic=2
      scanTag: DO
        ieq=INDEX(startTag(ic:nchars),'=')
        IF(ieq .EQ. 0) EXIT scanTag
        ieq=ieq+ic-1
        IF(startTag(ieq+1:ieq+1) .EQ. '=') THEN
          ierr=-2
          EXIT scanTag
        END IF

        !The name is the last word before '='. A blank must precede it, and
        !that blank must come after the previous value.
        namestp=VERIFY(startTag(1:ieq-1),blanks,.TRUE.)
        namestt=SCAN(startTag(1:namestp),blanks,.TRUE.)+1
        IF(namestt .LE. ic) THEN
          ierr=-3
          EXIT scanTag
        END IF

        !The value is between two equal quotes; blanks may precede it
        valstt=VERIFY(startTag(ieq+1:nchars),blanks)+ieq
        quote=startTag(valstt:valstt)
        IF(quote .NE. '"' .AND. quote .NE. "'") THEN
          ierr=-4
          EXIT scanTag
        END IF
        valstp=INDEX(startTag(valstt+1:nchars),quote)
        IF(valstp .EQ. 0) THEN
          ierr=-4
          EXIT scanTag
        END IF
        valstp=valstp+valstt

        tAttributes=tAttributes+1
        loc(:,tAttributes)=[namestt,namestp,valstt+1,valstp-1]
        ic=valstp+1
      END DO scanTag

      IF(ierr .NE. 0) THEN
        tAttributes=0
      ELSE
        ALLOCATE(attrNames(tAttributes))
        ALLOCATE(attrValues(tAttributes))
        DO i=1,tAttributes
          attrNames(i)=startTag(loc(1,i):loc(2,i))
          attrValues(i)=startTag(loc(3,i):loc(4,i))
        END DO
      END IF
    END IF
  ELSE
    ierr=-1
  ENDIF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END PROCEDURE parseTagAttributes

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE getChildTagInfo
  INTEGER( I4B ) :: nTagRemain,iLevel,i,iChild

  tChild=0
  IF(ALLOCATED(childTags)) DEALLOCATE(childTags)
  nTagRemain=tagEnd-tagStart-1
  ierr=-1
  IF(nTagRemain > 0) THEN
    iLevel=0
    DO i=tagStart+1,tagEnd-1
      IF(iTag(3,i) .EQ. EMPTY_ELEMENT_TAG .AND. iLevel .EQ. 0) THEN
        tChild=tChild+1
      ELSEIF(iTag(3,i) .EQ. START_TAG) THEN
        iLevel=iLevel+1
      ELSEIF(iTag(3,i) .EQ. END_TAG) THEN
        iLevel=iLevel-1
        IF(iLevel .EQ. 0) tChild=tChild+1
      ENDIF
    ENDDO
    IF(iLevel /= 0) THEN
      !This means there were not matching end tags!
      ierr=-2
      tChild=0
    ELSE
      ierr=0
      ALLOCATE(childTags(2,tChild))
      iLevel=0
      iChild=0
      DO i=tagStart+1,tagEnd-1
        IF(iTag(3,i) .EQ. EMPTY_ELEMENT_TAG .AND. iLevel .EQ. 0) THEN
          iChild=iChild+1
          childTags(:,iChild)=i
        ELSEIF(iTag(3,i) .EQ. START_TAG) THEN
          iLevel=iLevel+1
          IF(iLevel .EQ. 1) THEN
            iChild=iChild+1
            childTags(1,iChild)=i
          ENDIF
        ELSEIF(iTag(3,i) .EQ. END_TAG) THEN
          iLevel=iLevel-1
          IF(iLevel .EQ. 0) childTags(2,iChild)=i
        ENDIF
      ENDDO
    ENDIF
  ENDIF
END PROCEDURE getChildTagInfo

!----------------------------------------------------------------------------
!                                                                   isEmpty
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_isEmpty
  ans=( obj%content%LEN_TRIM() .EQ. 0 .AND. &
    & .NOT. ASSOCIATED(obj%children) )
END PROCEDURE xmlTag_isEmpty

!----------------------------------------------------------------------------
!                                                                 hasParent
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_hasParent
  ans = ASSOCIATED( obj%parent )
END PROCEDURE xmlTag_hasParent

!----------------------------------------------------------------------------
!                                                          getParentPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_getParentPointer
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "xmlTag_getParentPointer()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  NULLIFY( ans )
  ans => obj%parent

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END PROCEDURE xmlTag_getParentPointer

!----------------------------------------------------------------------------
!                                                               hasChildren
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_hasChildren
  ans = ASSOCIATED( obj%children )
END PROCEDURE xmlTag_hasChildren

!----------------------------------------------------------------------------
!                                                        getChildrenPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_getChildrenPointer
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "xmlTag_getChildrenPointer()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  NULLIFY( ans )
  ans => obj%children

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END PROCEDURE xmlTag_getChildrenPointer

!----------------------------------------------------------------------------
!                                                              getAttribute
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_getAttributes
  INTEGER( I4B ) :: i
  IF(ALLOCATED(names)) DEALLOCATE(names)
  IF(ALLOCATED(values)) DEALLOCATE(values)
  ALLOCATE(names(obj%tAttributes))
  ALLOCATE(values(obj%tAttributes))
  DO i=1,obj%tAttributes
    names(i)=obj%attrNames(i)
    values(i)=obj%attrValues(i)
  END DO
END PROCEDURE xmlTag_getAttributes

!----------------------------------------------------------------------------
!                                                         getAttributeValue
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_getAttributeValue
  INTEGER( I4B ) :: i
  value=''
  DO i=1,obj%tAttributes
    IF(name == obj%attrNames(i)) THEN
      value=obj%attrValues(i)
      EXIT
    END IF
  END DO
END PROCEDURE xmlTag_getAttributeValue

!----------------------------------------------------------------------------
!                                                               getContent
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_getContent
  ans=obj%content
END PROCEDURE xmlTag_getContent

!----------------------------------------------------------------------------
!                                                                  StartTag
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_StartTag
  INTEGER( I4B ) :: ii
  ans = '<' // TRIM( obj%name )
  DO ii = 1, obj%tAttributes
    ans = ans//CHAR_SPACE//TRIM(obj%attrNames(ii))//'="'// &
      & obj%attrValues(ii)%chars()//'"'
  END DO
  ans = ans // '>'
  IF( PRESENT(isIndented) ) THEN
    IF( isIndented ) ans = REPEAT( CHAR_SPACE, obj%indent ) // ans
  END IF
END PROCEDURE xmlTag_StartTag

!----------------------------------------------------------------------------
!                                                                  EndTag
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_EndTag
  ans = '</' // TRIM( obj%name ) // '>'
  IF( PRESENT(isIndented) ) THEN
    IF( isIndented ) ans = REPEAT( CHAR_SPACE, obj%indent ) // ans
  END IF
END PROCEDURE xmlTag_EndTag

!----------------------------------------------------------------------------
!                                                            SelfClosingTag
!----------------------------------------------------------------------------


MODULE PROCEDURE xmlTag_SelfClosingTag
  INTEGER( I4B ) :: ii
  ans = '<' // TRIM( obj%name )
  DO ii = 1, obj%tAttributes
    ans = ans//CHAR_SPACE//TRIM(obj%attrNames(ii))//'="'// &
      & obj%attrValues(ii)%chars()//'"'
  END DO
  ans = ans//'/>'
  if (present(isIndented)) then
    if (isIndented) ans = REPEAT(' ', obj%indent)//ans
  endif
END PROCEDURE xmlTag_SelfClosingTag

!----------------------------------------------------------------------------
!                                                                 Stringify
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlTag_Stringify
  LOGICAL( LGT ) :: isContentIndented0
  LOGICAL( LGT ) :: onlyStart0
  LOGICAL( LGT ) :: onlyContent0
  LOGICAL( LGT ) :: onlyEnd0
  !>
  isContentIndented0 = INPUT( option=isContentIndented, default=.FALSE.)
  onlyStart0 = INPUT( option=onlyStart, default=.FALSE.)
  onlyContent0 = INPUT( option=onlyContent, default=.FALSE.)
  onlyEnd0 = INPUT( option=onlyEnd, default=.FALSE.)
  !> ans must be allocated in every branch
  ans = ''
  IF( onlyStart0 ) THEN
    ans = obj%StartTag(isIndented=isIndented)
  ELSE IF( onlyContent0 ) THEN
    IF( LEN_TRIM( obj%content ) .NE. 0 ) THEN
      IF( isContentIndented0 ) THEN
        ans = repeat( CHAR_SPACE, obj%indent+2 ) // TRIM(obj%content)
      ELSE
        ans = obj%content%chars()
      END IF
    END IF
  ELSE IF( onlyEnd0 ) THEN
    ans = obj%EndTag(isIndented=isIndented)
  ELSE
    IF( LEN_TRIM( obj%name ) .NE. 0 ) THEN
      IF( obj%isSelfClosing ) then
        ans = obj%SelfClosingTag( isIndented=isIndented )
      ELSE
        ans = obj%StartTag( isIndented=isIndented )
        IF( obj%content%is_allocated() ) THEN
          IF( isContentIndented0 ) THEN
            ans = ans // new_line('a') // &
              & REPEAT( CHAR_SPACE, obj%indent+2 ) // &
              & TRIM( obj%content ) // new_line('a') // &
              & REPEAT( CHAR_SPACE, obj%indent )
          ELSE
            ans = ans // TRIM( obj%content )
          END IF
        END IF
        ans = ans // obj%EndTag()
      END IF
    END IF
  END IF
END PROCEDURE xmlTag_Stringify

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------
END SUBMODULE GetMethods