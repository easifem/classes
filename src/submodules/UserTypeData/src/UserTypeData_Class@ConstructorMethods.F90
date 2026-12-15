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

SUBMODULE(UserTypeData_Class) ConstructorMethods
USE ExceptionHandler_Class, ONLY: e
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: fileopt => TypeFileOpt

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = __FILE__
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                              AllocateFields
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AllocateFields
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AllocateFields()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. ALLOCATED(obj%fields)
CALL AssertError1(isok, myName, &
                  "obj%fields is already allocated")
#endif

ALLOCATE (obj%fields(tsize))

DO ii = 1, tsize
  obj%fields(ii)%ptr => NULL()
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_AllocateFields

!----------------------------------------------------------------------------
!                                                            AllocateMethods
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AllocateMethods
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_AllocateMethods()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = .NOT. ALLOCATED(obj%methods)
CALL AssertError1(isok, myName, &
                  "obj%methods is already allocated")
#endif

ALLOCATE (obj%methods(tsize))

DO ii = 1, tsize
  obj%methods(ii)%ptr => NULL()
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_AllocateMethods

!----------------------------------------------------------------------------
!                                                                 ParseLine1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ParseLine1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ParseLine1()"
#endif

CHARACTER(*), PARAMETER :: abstractStr = "ABSTRACT"
CHARACTER(*), PARAMETER :: typeStr = "TYPE"
CHARACTER(*), PARAMETER :: extendsStr = "EXTENDS"
CHARACTER(*), PARAMETER :: sep = "::"
CHARACTER(:), ALLOCATABLE :: line, uline, attr, token
TYPE(String) :: astr
INTEGER(I4B) :: isep, istart, iend, icomma
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%code = aline
CALL obj%SetHeaderLine(aline)

! line is aline without blanks around it; uline is its upper case
! copy, so both have the same length
line = TRIM(ADJUSTL(aline%chars()))
astr = aline%upper()
uline = TRIM(ADJUSTL(astr%chars()))

#ifdef DEBUG_VER
isok = INDEX(uline, typeStr) .EQ. 1
CALL AssertError1(isok, myName, &
                  "TYPE not found in the user type header line")
#endif

! attr is the upper case attribute part, astr is the name
isep = INDEX(uline, sep)
isok = isep .NE. math%zero_i
IF (isok) THEN
  attr = uline(1:isep - 1)
  astr = line(isep + LEN(sep):)
ELSE
  attr = typeStr
  astr = line(LEN(typeStr) + 1:)
END IF

CALL obj%SetName(astr)

! Check each comma separated attribute for the keywords
obj%isChild = .FALSE.
obj%isAbstract = .FALSE.
istart = 1
attrLoop: DO
  icomma = INDEX(attr(istart:), ",")
  isok = icomma .EQ. math%zero_i
  IF (isok) THEN
    iend = LEN(attr)
  ELSE
    iend = istart + icomma - 2
  END IF

  token = TRIM(ADJUSTL(attr(istart:iend)))
  IF (INDEX(token, extendsStr) .EQ. 1) obj%isChild = .TRUE.
  IF (token .EQ. abstractStr) obj%isAbstract = .TRUE.

  IF (isok) EXIT attrLoop
  istart = iend + 2
END DO attrLoop

astr = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ParseLine1

!----------------------------------------------------------------------------
!                                                                 ParseLine2
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ParseLine2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ParseLine2()"
CHARACTER(*), PARAMETER :: endtypeStr = "END TYPE"
CHARACTER(*), PARAMETER :: endtypeStr2 = "ENDTYPE"
TYPE(String) :: templine
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%code = obj%code//fileopt%lf//aline

#ifdef DEBUG_VER
templine = aline%upper()
templine = templine%ADJUSTL()
isok = templine%start_with(prefix=endtypeStr) .OR. &
       templine%start_with(prefix=endtypeStr2)
CALL AssertError1(isok, myName, &
                  "line does not start with END TYPE")
templine = ""
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ParseLine2

!----------------------------------------------------------------------------
!                                                             Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
