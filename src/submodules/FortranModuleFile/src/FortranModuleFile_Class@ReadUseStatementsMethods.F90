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

SUBMODULE(FortranModuleFile_Class) ReadUseStatementsMethods
USE ExceptionHandler_Class, ONLY: e
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: fileopt => TypeFileOpt
USE Display_Method, ONLY: Display
USE InputUtility, ONLY: Input

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                            ReadUseStatement
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadUseStatements
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadUseStatements()"
#endif

CHARACTER(*), PARAMETER :: useStr = "USE"
CHARACTER(*), PARAMETER :: implicitStr = "IMPLICIT"
INTEGER(I4B) :: numLineRead0, iline
TYPE(String) :: aline, upperLine
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

numLineRead = 0

loop1: DO
  CALL obj%ReadFortranLine( &
    aline=aline, lineLoc=lineLoc, numLineRead=numLineRead0, &
    isFound=isok, readSingleLine=math%no)

  numLineRead = numLineRead + numLineRead0

  ! Exit if end of file is reached
  IF (.NOT. isok) EXIT loop1

  ! Skip preprocessor lines, they can be around USE statements
  isok = aline%start_with(prefix=fileopt%hash)
  IF (isok) CYCLE loop1

  upperLine = aline%upper()

  isok = upperLine%start_with(prefix=useStr//fileopt%space) .OR. &
         upperLine%start_with(prefix=useStr//fileopt%comma) .OR. &
         upperLine%start_with(prefix=useStr//":")
  IF (isok) THEN
    CALL AppendToModuleUsed(moduleUsed=obj%moduleUsed, aline=aline)
    CYCLE loop1
  END IF

  ! The IMPLICIT statement ends the USE statements, nothing else reads it
  isok = upperLine%start_with(prefix=implicitStr)
  IF (isok) EXIT loop1

  ! Put back any other statement, and the comments before it
  DO iline = 1, numLineRead0
    CALL obj%BACKSPACE()
  END DO
  lineLoc = lineLoc - numLineRead0
  numLineRead = numLineRead - numLineRead0
  EXIT loop1

END DO loop1

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReadUseStatements

!----------------------------------------------------------------------------
!                                                         AppendToModuleUsed
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-02
! summary: Parse a USE statement and append the module name to moduleUsed
!
! The names in moduleUsed are separated by line feed characters.
! A name that is already there is not added again.

SUBROUTINE AppendToModuleUsed(moduleUsed, aline)
  TYPE(String), INTENT(INOUT) :: moduleUsed
  !! names of the used modules
  TYPE(String), INTENT(IN) :: aline
  !! USE statement, it starts with USE

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AppendToModuleUsed()"
#endif
  CHARACTER(*), PARAMETER :: nameChars = &
                             "abcdefghijklmnopqrstuvwxyz"// &
                             "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_"
  INTEGER(I4B), PARAMETER :: lenUse = 3
  CHARACTER(:), ALLOCATABLE :: line, modUsedName
  TYPE(String) :: upperList, upperName
  LOGICAL(LGT) :: isok
  INTEGER(I4B) :: istart, iend

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! Remove USE, and the module nature in USE, INTRINSIC :: name
  line = aline%slice(lenUse + 1, aline%LEN_TRIM())
  istart = VERIFY(line, " &"//fileopt%lf)
  isok = SCAN(line(istart:istart), ",:") .EQ. 1
  IF (isok) THEN
    istart = INDEX(line, "::")
    line = line(istart + 2:)
  END IF

  ! The module name is the first word that is left
  istart = SCAN(line, nameChars)
  iend = istart + VERIFY(line(istart:)//fileopt%space, nameChars) - 2
  modUsedName = line(istart:iend)

  ! Fortran names are not case sensitive
  upperList = fileopt%lf//moduleUsed//fileopt%lf
  upperList = upperList%upper()
  upperName = fileopt%lf//modUsedName//fileopt%lf
  upperName = upperName%upper()
  isok = INDEX(upperList%chars(), upperName%chars()) .EQ. 0

  IF (isok) THEN
    IF (moduleUsed%LEN_TRIM() .EQ. 0) THEN
      moduleUsed = modUsedName
    ELSE
      moduleUsed = moduleUsed//fileopt%lf//modUsedName
    END IF
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE AppendToModuleUsed

!----------------------------------------------------------------------------
!                                                             Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ReadUseStatementsMethods
