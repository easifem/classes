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

SUBMODULE(TxtFile_Class) ReadMethods
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: IOSTAT_END
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: IOSTAT_EOR
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: DFP
USE IntVector_Method, ONLY: ASSIGNMENT(=)
USE IntVector_Method, ONLY: Initiate
USE IntVector_Method, ONLY: Reallocate
USE ReallocateUtility, ONLY: Reallocate
USE RealVector_Method, ONLY: ASSIGNMENT(=)
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Reallocate
USE String_Class, ONLY: TRIM

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TxtFile_Class@ReadMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 readLine
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadLine
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadLine()"
#endif
CHARACTER(maxStrLen) :: buffer, iomsg0
INTEGER(I4B) :: buffer_size, eioerr, ioerr
LOGICAL(LGT) :: abool

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ioerr = 0
iomsg0 = ""
val = ""

abool = obj%IsOpen() .AND. .NOT. obj%IsEOF()

IF (abool) THEN

  ! Stop at the end of the line, at the end of the file or on an error
  DO WHILE (ioerr .EQ. 0)

    ! Repeatedly read chunks of current input
    ! file line into buffer

    READ (UNIT=obj%GetUnitNo(), FMT='(a)', SIZE=buffer_size, &
          ADVANCE='NO', IOSTAT=ioerr, IOMSG=iomsg0) buffer

    IF (ioerr .EQ. IOSTAT_END) THEN
      ! end of file
      CALL obj%SetEOFstat(.TRUE.)
      ! Done reading line. Append last buffer to line.

    ELSE IF (ioerr .EQ. IOSTAT_EOR) THEN
      val = val//TRIM(buffer)

      IF (obj%echostat) THEN

        WRITE (UNIT=obj%echounit, FMT='(a)', IOSTAT=eioerr) val%chars()

#ifdef DEBUG_VER
        IF (eioerr .NE. 0) THEN
          CALL e%RaiseError(modName//'::'//myName//" - "// &
                            'Error echoing line to UNIT='// &
                            tostring(obj%echounit)// &
                            ' (IOSTAT='//tostring(eioerr)//')!')
        END IF
#endif

      END IF

      val = TRIM(val)

    ELSE IF (ioerr .GT. 0) THEN

      ! Error reading line from input file
#ifdef DEBUG_VER
      CALL e%RaiseError(modName//'::'//myName//" - "// &
                        'Error reading one line from input file (IOSTAT='// &
                        tostring(ioerr)//')!')
#endif

    ELSE

      ! Still reading current line. Append buffer to line
      val = val//buffer

    END IF

  END DO
END IF

IF (PRESENT(iostat)) iostat = ioerr
IF (PRESENT(iomsg)) iomsg = iomsg0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_ReadLine

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadLines
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadLines()"
#endif
INTEGER(I4B) :: nn, ioerr, jj
TYPE(String) :: aline
LOGICAL(LGT) :: isok, abool

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nn = obj%GetTotalRecords(ignoreComment=ignoreComment, &
                         ignoreBlank=ignoreBlank, commentSymbol=commentSymbol)

IF (ALLOCATED(val)) DEALLOCATE (val)
ALLOCATE (val(nn))

ioerr = 0
jj = 0

abool = obj%IsOpen() .AND. .NOT. obj%IsEOF()

IF (abool) THEN

  readLoop: DO

    CALL obj%ReadLine(val=aline, iostat=ioerr, iomsg=iomsg)

    IF (obj%IsEOF() .OR. ioerr .GT. 0) EXIT readLoop

    isok = obj%IsValidRecord(aline=aline, ignoreComment=ignoreComment, &
                             ignoreBlank=ignoreBlank, &
                             commentSymbol=commentSymbol)

    IF (isok) THEN
      jj = jj + 1
      val(jj) = aline
    END IF

  END DO readLoop

  aline = ""

END IF

#ifdef DEBUG_VER
IF (ioerr .GT. 0) THEN
  CALL e%RaiseError(modName//'::'//myName//" - "// &
                    'Error reading lines from the file (IOSTAT='// &
                    tostring(ioerr)//')!')
END IF
#endif

IF (PRESENT(iostat)) iostat = ioerr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_ReadLines

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read1()"
#endif
TYPE(String) :: aline

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%ReadLine(val=aline, iostat=iostat, iomsg=iomsg)
val = aline%chars()
aline = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_Read1

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read2()"
#endif
LOGICAL(LGT) :: val_kind
#include "./include/Read_Scalar.F90"
IF (PRESENT(iostat)) iostat = ioerr
END PROCEDURE obj_Read2

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read3()"
#endif
INTEGER(INT8) :: val_kind
#include "./include/Read_Scalar.F90"
IF (PRESENT(iostat)) iostat = ioerr
END PROCEDURE obj_Read3

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read4()"
#endif
INTEGER(INT16) :: val_kind
#include "./include/Read_Scalar.F90"
IF (PRESENT(iostat)) iostat = ioerr
END PROCEDURE obj_Read4

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read5()"
#endif
INTEGER(INT32) :: val_kind
#include "./include/Read_Scalar.F90"
iostat = ioerr
END PROCEDURE obj_Read5

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read6()"
#endif
INTEGER(INT64) :: val_kind
#include "./include/Read_Scalar.F90"
iostat = ioerr
END PROCEDURE obj_Read6

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read7()"
#endif
REAL(REAL32) :: val_kind
#include "./include/Read_Scalar.F90"
IF (PRESENT(iostat)) iostat = ioerr
END PROCEDURE obj_Read7

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read8()"
#endif
REAL(REAL64) :: val_kind
#include "./include/Read_Scalar.F90"
IF (PRESENT(iostat)) iostat = ioerr
END PROCEDURE obj_Read8

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read15
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read15()"
#endif
LOGICAL(LGT) :: val_kind
#include "./include/Read_Vector.F90"
END PROCEDURE obj_Read15

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read9
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read9()"
#endif
INTEGER(INT8) :: val_kind
#include "./include/Read_Vector.F90"
END PROCEDURE obj_Read9

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read10
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read10()"
#endif
INTEGER(INT16) :: val_kind
#include "./include/Read_Vector.F90"
END PROCEDURE obj_Read10

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read11
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read11()"
#endif
INTEGER(INT32) :: val_kind
#include "./include/Read_Vector.F90"
END PROCEDURE obj_Read11

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read12
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read12()"
#endif
INTEGER(INT64) :: val_kind
#include "./include/Read_Vector.F90"
END PROCEDURE obj_Read12

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read16
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read16()"
#endif
REAL(REAL32) :: val_kind
#include "./include/Read_Vector.F90"
END PROCEDURE obj_Read16

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read17
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read17()"
#endif
REAL(REAL64) :: val_kind
#include "./include/Read_Vector.F90"
END PROCEDURE obj_Read17

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read13
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read13()"
#endif
INTEGER(I4B) :: val_kind
#include "./include/Read_IntRealVector.F90"
END PROCEDURE obj_Read13

!----------------------------------------------------------------------------
!                                                                      Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read18
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read18()"
#endif
REAL(DFP) :: val_kind
#include "./include/Read_IntRealVector.F90"
END PROCEDURE obj_Read18

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read14
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read14()"
#endif
INTEGER(I4B) :: val_kind
#include "./include/Read_Vector_IntRealVector.F90"
END PROCEDURE obj_Read14

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read19
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read19()"
#endif
REAL(DFP) :: val_kind
#include "./include/Read_Vector_IntRealVector.F90"
END PROCEDURE obj_Read19

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read20
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read20()"
#endif
INTEGER(INT8) :: val_kind
#include "./include/Read_Matrix.F90"
END PROCEDURE obj_Read20

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read21
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read21()"
#endif
INTEGER(INT16) :: val_kind
#include "./include/Read_Matrix.F90"
END PROCEDURE obj_Read21

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read22
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read22()"
#endif
INTEGER(INT32) :: val_kind
#include "./include/Read_Matrix.F90"
END PROCEDURE obj_Read22

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read23
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read23()"
#endif
INTEGER(INT64) :: val_kind
#include "./include/Read_Matrix.F90"
END PROCEDURE obj_Read23

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read24
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read24()"
#endif
REAL(REAL32) :: val_kind
#include "./include/Read_Matrix.F90"
END PROCEDURE obj_Read24

!----------------------------------------------------------------------------
!                                                                 Read
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Read25
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Read25()"
#endif
REAL(REAL64) :: val_kind
#include "./include/Read_Matrix.F90"
END PROCEDURE obj_Read25

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ReadMethods
