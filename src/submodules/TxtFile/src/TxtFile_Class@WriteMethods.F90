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

SUBMODULE(TxtFile_Class) WriteMethods
USE IntVector_Method, ONLY: IsInitiated
USE PENF, ONLY: STR
USE RealVector_Method, ONLY: IsInitiated
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TxtFile_Class@WriteMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                    convertMarkdownToSource
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_convertMarkdownToSource
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_convertMarkdownToSource()"
#endif
TYPE(String) :: aline, lang0
INTEGER(I4B) :: iostat
INTEGER(I4B) :: inUnit
INTEGER(I4B) :: outUnit
INTEGER(I4B) :: tagcount
INTEGER(I4B) :: ii
LOGICAL(LGT) :: insideCodeBlock
CHARACTER(len=100) :: iomsg
CHARACTER(len=3) :: fence

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')

IF (.NOT. obj%isInitiated() .OR. .NOT. obj%isOpen()) &
  & CALL e%RaiseError(modName//"::"//myName//" - "// &
  & 'Markdown file is not initiated.')

IF (.NOT. outfile%isInitiated() .OR. .NOT. outfile%isOpen()) &
  & CALL e%RaiseError(modName//"::"//myName//" - "// &
  & 'output file is not initiated')

IF (.NOT. obj%isRead()) &
  & CALL e%RaiseError(modName//"::"//myName//" - "// &
  & 'Markdown file does not have read access')

IF (.NOT. outfile%isWrite()) &
  & CALL e%RaiseError(modName//"::"//myName//" - "// &
  & 'Source file does not have write access')
#endif

IF (PRESENT(lang)) THEN
  lang0 = TRIM(lang)
ELSE
  lang0 = "fortran"
END IF

inUnit = obj%getUnitNo()
outUnit = outfile%getUnitNo()
insideCodeBlock = .FALSE.
tagcount = 0

readLoop: DO
  CALL obj%readLine(val=aline, iostat=iostat, iomsg=iomsg)
  IF (obj%isEOF() .OR. iostat .GT. 0) EXIT readLoop

  ! First three characters after the leading blanks. The assignment pads
  ! a short line with blanks.
  fence = ADJUSTL(aline%chars())

  IF (fence .EQ. '```') THEN
    ! The fence line itself is not code, so it is not written
    tagcount = tagcount + 1
    insideCodeBlock = .FALSE.

    ! An odd tagcount means that this fence opens a block
    IF (MOD(tagcount, 2) .NE. 0) THEN
      ii = aline%INDEX(lang0)
      insideCodeBlock = ii .NE. 0
    END IF

    CYCLE readLoop
  END IF

  IF (insideCodeBlock) WRITE (outUnit, "(a)") aline%chars()

END DO readLoop

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_convertMarkdownToSource

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Blank
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Blank()"
#endif
INTEGER(I4B) :: ioerr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isOpen() .AND. obj%isWrite()) THEN
  WRITE ( &
    & UNIT=obj%getUnitNo(), &
    & FMT='(A)', &
    & ADVANCE="YES", &
    & IOSTAT=ioerr) ""
#ifdef DEBUG_VER
ELSE
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & 'Either file is closed or it does not have write access')
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_write_Blank

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Line
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Line()"
#endif
INTEGER(I4B) :: ioerr
CHARACTER(LEN=3) :: adv0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isOpen() .AND. obj%isWrite()) THEN
  IF (PRESENT(advance)) THEN
    adv0 = TRIM(UpperCase(advance))
  ELSE
    adv0 = "YES"
  END IF
  IF (TRIM(adv0) .EQ. "YES") THEN
    WRITE ( &
      & UNIT=obj%getUnitNo(), &
      & FMT='(A)', &
      & ADVANCE="YES", &
      & IOSTAT=ioerr, &
      & IOMSG=iomsg) val%chars()
  ELSE
    WRITE ( &
      & UNIT=obj%getUnitNo(), &
      & FMT='(A)', &
      & ADVANCE="NO", &
      & IOSTAT=ioerr, &
      & IOMSG=iomsg) val%chars()//obj%separator
      !! no TRIM here, the default separator is a space
  END IF
  IF (PRESENT(iostat)) iostat = ioerr
#ifdef DEBUG_VER
ELSE
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & 'Either file is closed or it does not have write access')
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_write_Line

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Lines
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Lines()"
#endif
CHARACTER(LEN=3) :: adv0
INTEGER(I4B) :: ii, unit, ioerr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isOpen() .AND. obj%isWrite()) THEN
  IF (PRESENT(advance)) THEN
    adv0 = UpperCase(advance)
  ELSE
    adv0 = "YES"
  END IF
  unit = obj%getUnitNo()
  DO ii = 1, SIZE(val)
    WRITE ( &
      & UNIT=unit, &
      & FMT='(A)', &
      & ADVANCE=adv0, &
      & IOSTAT=ioerr, &
      & IOMSG=iomsg) val(ii)%chars()
  END DO
  IF (PRESENT(iostat)) iostat = ioerr
#ifdef DEBUG_VER
ELSE
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    & 'Either file is closed or it does not have write access')
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_write_Lines

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Char
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Char()"
#endif
TYPE(String) :: aline

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

aline = val
CALL obj%writeLine( &
  & val=aline, &
  & iostat=iostat, &
  & iomsg=iomsg, &
  & advance=advance)
aline = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_write_Char

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Int8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Int8()"
#endif
#include "./Write_Scalar.F90"
END PROCEDURE txt_write_Int8

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Int16
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Int16()"
#endif
#include "./Write_Scalar.F90"
END PROCEDURE txt_write_Int16

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Int32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Int32()"
#endif
#include "./Write_Scalar.F90"
END PROCEDURE txt_write_Int32

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Int64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Int64()"
#endif
#include "./Write_Scalar.F90"
END PROCEDURE txt_write_Int64

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Real32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Real32()"
#endif
#include "./Write_Scalar.F90"
END PROCEDURE txt_write_Real32

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_Real64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_Real64()"
#endif
#include "./Write_Scalar.F90"
END PROCEDURE txt_write_Real64

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_vec_Int8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_vec_Int8()"
#endif
#include "./Write_Vector.F90"
END PROCEDURE txt_write_vec_Int8

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_vec_Int16
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_vec_Int16()"
#endif
#include "./Write_Vector.F90"
END PROCEDURE txt_write_vec_Int16

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_vec_Int32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_vec_Int32()"
#endif
#include "./Write_Vector.F90"
END PROCEDURE txt_write_vec_Int32

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_vec_Int64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_vec_Int64()"
#endif
#include "./Write_Vector.F90"
END PROCEDURE txt_write_vec_Int64

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_IntVector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_IntVector()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (isInitiated(val)) THEN
  ! The storage val%val can be longer than the data
  CALL obj%WRITE( &
    & val=val%val(1:val%tsize), &
    & iostat=iostat, &
    & iomsg=iomsg, &
    & advance=advance, &
    & orient=orient)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_write_IntVector

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_vec_IntVector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_vec_IntVector()"
#endif
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

DO ii = 1, SIZE(val)
  ! The storage val(ii)%val can be longer than the data
  CALL obj%WRITE( &
    & val=val(ii)%val(1:val(ii)%tsize), &
    & iostat=iostat, &
    & iomsg=iomsg, &
    & advance=advance, &
    & orient="ROW")
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_write_vec_IntVector

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_vec_Real32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_vec_Real32()"
#endif
#include "./Write_Vector.F90"
END PROCEDURE txt_write_vec_Real32

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_vec_Real64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_vec_Real64()"
#endif
#include "./Write_Vector.F90"
END PROCEDURE txt_write_vec_Real64

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_RealVector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_RealVector()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (isInitiated(val)) THEN
  CALL obj%WRITE( &
    & val=val%val, &
    & iostat=iostat, &
    & iomsg=iomsg, &
    & advance=advance, &
    & orient=orient)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_write_RealVector

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_vec_RealVector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_vec_RealVector()"
#endif
INTEGER(I4B) :: ii

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

DO ii = 1, SIZE(val)
  CALL obj%WRITE( &
    & val=val(ii)%val, &
    & iostat=iostat, &
    & iomsg=iomsg, &
    & advance=advance, &
    & orient="ROW")
END DO

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE txt_write_vec_RealVector

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_mat_Int8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_mat_Int8()"
#endif
#include "./Write_Matrix.F90"
END PROCEDURE txt_write_mat_Int8

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_mat_Int16
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_mat_Int16()"
#endif
#include "./Write_Matrix.F90"
END PROCEDURE txt_write_mat_Int16

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_mat_Int32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_mat_Int32()"
#endif
#include "./Write_Matrix.F90"
END PROCEDURE txt_write_mat_Int32

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_mat_Int64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_mat_Int64()"
#endif
#include "./Write_Matrix.F90"
END PROCEDURE txt_write_mat_Int64

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_mat_Real32
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_mat_Real32()"
#endif
#include "./Write_Matrix.F90"
END PROCEDURE txt_write_mat_Real32

!----------------------------------------------------------------------------
!                                                                 write
!----------------------------------------------------------------------------

MODULE PROCEDURE txt_write_mat_Real64
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "txt_write_mat_Real64()"
#endif
#include "./Write_Matrix.F90"
END PROCEDURE txt_write_mat_Real64

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------
END SUBMODULE WriteMethods
