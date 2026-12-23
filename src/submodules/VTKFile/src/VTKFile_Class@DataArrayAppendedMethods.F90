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

SUBMODULE(VTKFile_Class) DataArrayAppendedMethods
#ifdef DEBUG_VER
USE penf, ONLY: str
#endif

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           WriteDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteDataArray_Appended
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteDataArray_Appended()"
#endif

TYPE(String) :: name, names(1), values(1)
INTEGER(I4B) :: iostat, nByte, dataarray_dim
CHARACTER(LEN=2) :: dataarray_type
CHARACTER(256) :: iomsg
REAL(REAL64), ALLOCATABLE :: dataarray_R8P(:)
REAL(REAL32), ALLOCATABLE :: dataarray_R4P(:)
INTEGER(INT64), ALLOCATABLE :: dataarray_I8P(:)
INTEGER(INT32), ALLOCATABLE :: dataarray_I4P(:)
INTEGER(INT16), ALLOCATABLE :: dataarray_I2P(:)
INTEGER(INT8), ALLOCATABLE :: dataarray_I1P(:)
LOGICAL(LGT) :: isRaw

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%DataFormat .EQ. VTK_APPENDED) THEN
  isRaw = obj%encoding4Appended%chars() .EQ. 'raw'
  name = "AppendedData"
  names(1) = "encoding"
  values(1) = TRIM(obj%encoding4Appended%chars())
  CALL obj%WriteStartTag(name=name, attrNames=names, attrValues=values)

  ! Raw bytes cannot go to a formatted unit
  IF (isRaw) THEN
    CALL reopen_file(isStream=.TRUE.)
    WRITE (unit=obj%unitNo) '_'
  ELSE
    WRITE (unit=obj%unitNo, fmt="(A)", iostat=iostat, iomsg=iomsg, &
           ADVANCE="NO") '_'
#ifdef DEBUG_VER
    CALL check_iostat('writing the start of the appended data')
#endif
  END IF

  REWIND (obj%scratch)
  DO
    CALL read_dataarray_from_scratch
    IF (iostat .EQ. 0) CALL write_dataarray_on_xml
    IF (IS_IOSTAT_END(iostat)) EXIT
  END DO

  IF (isRaw) THEN
    WRITE (unit=obj%unitNo) CHAR_LF
    CALL reopen_file(isStream=.FALSE.)
  ELSE
    ! End the record that ADVANCE="NO" kept open
    WRITE (unit=obj%unitNo, fmt="(A)", iostat=iostat, iomsg=iomsg) ''
#ifdef DEBUG_VER
    CALL check_iostat('writing the end of the appended data')
#endif
  END IF

  CALL obj%WriteEndTag(name=name)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

CONTAINS

#ifdef DEBUG_VER
! Raise an error if the last input or output statement failed.
SUBROUTINE check_iostat(action)
  CHARACTER(*), INTENT(IN) :: action
  !! what the statement was doing

  IF (iostat .NE. 0) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: Error while '//action// &
                      ', iostat = '//TRIM(str(iostat, .TRUE.))// &
                      ' error msg :: '//TRIM(iomsg))
  END IF
END SUBROUTINE check_iostat
#endif

! Close the xml file and open it again at its end.
SUBROUTINE reopen_file(isStream)
  LOGICAL(LGT), INTENT(IN) :: isStream
  !! if true, open it for unformatted stream access, else for
  !! formatted sequential access, as `OPEN` of XMLFile_ does

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "reopen_file()"
#endif
  CHARACTER(4096) :: filename
  CHARACTER(9) :: actionvar

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  INQUIRE (unit=obj%unitNo, name=filename, action=actionvar)
  CLOSE (unit=obj%unitNo)

  IF (isStream) THEN
    OPEN (newunit=obj%unitNo, file=TRIM(filename), status='OLD', &
          access='STREAM', form='UNFORMATTED', position='APPEND', &
          action=TRIM(actionvar))
  ELSE
    OPEN (newunit=obj%unitNo, file=TRIM(filename), status='OLD', &
          access='SEQUENTIAL', form='FORMATTED', position='APPEND', &
          action=TRIM(actionvar), encoding='UTF-8')
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE reopen_file

! Read the current data array from the scratch file.
SUBROUTINE read_dataarray_from_scratch
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "read_dataarray_from_scratch()"

  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  READ (unit=obj%scratch, iostat=iostat, iomsg=iomsg) &
    nByte, dataarray_type, dataarray_dim

  IF (IS_IOSTAT_END(iostat)) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

#ifdef DEBUG_VER
  CALL check_iostat('reading the header of a data array from the scratch &
                    &file')
#endif

  SELECT CASE (dataarray_type)
  CASE ('R8')
    IF (ALLOCATED(dataarray_R8P)) DEALLOCATE (dataarray_R8P)
    ALLOCATE (dataarray_R8P(1:dataarray_dim))
    READ (unit=obj%scratch, iostat=iostat, iomsg=iomsg) dataarray_R8P
  CASE ('R4')
    IF (ALLOCATED(dataarray_R4P)) DEALLOCATE (dataarray_R4P)
    ALLOCATE (dataarray_R4P(1:dataarray_dim))
    READ (unit=obj%scratch, iostat=iostat, iomsg=iomsg) dataarray_R4P
  CASE ('I8')
    IF (ALLOCATED(dataarray_I8P)) DEALLOCATE (dataarray_I8P)
    ALLOCATE (dataarray_I8P(1:dataarray_dim))
    READ (unit=obj%scratch, iostat=iostat, iomsg=iomsg) dataarray_I8P
  CASE ('I4')
    IF (ALLOCATED(dataarray_I4P)) DEALLOCATE (dataarray_I4P)
    ALLOCATE (dataarray_I4P(1:dataarray_dim))
    READ (unit=obj%scratch, iostat=iostat, iomsg=iomsg) dataarray_I4P
  CASE ('I2')
    IF (ALLOCATED(dataarray_I2P)) DEALLOCATE (dataarray_I2P)
    ALLOCATE (dataarray_I2P(1:dataarray_dim))
    READ (unit=obj%scratch, iostat=iostat, iomsg=iomsg) dataarray_I2P
  CASE ('I1')
    IF (ALLOCATED(dataarray_I1P)) DEALLOCATE (dataarray_I1P)
    ALLOCATE (dataarray_I1P(1:dataarray_dim))
    READ (unit=obj%scratch, iostat=iostat, iomsg=iomsg) dataarray_I1P
  CASE DEFAULT
    iostat = 1
#ifdef DEBUG_VER
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: Bad dataarray_type = '// &
                      dataarray_type// &
                      ' bytes = '//TRIM(str(nByte, .TRUE.))// &
                      ' dataarray dimension = '// &
                      TRIM(str(dataarray_dim, .TRUE.)))
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END SELECT

#ifdef DEBUG_VER
  CALL check_iostat('reading a data array from the scratch file')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE read_dataarray_from_scratch

! Write the current data array on the xml file.
SUBROUTINE write_dataarray_on_xml
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "write_dataarray_on_xml()"
#endif
  CHARACTER(len=:), ALLOCATABLE :: content

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (isRaw) THEN
    ! The size in bytes as a 4-byte integer, then the bytes of the values
    SELECT CASE (dataarray_type)
    CASE ('R8')
      WRITE (unit=obj%unitNo) INT(nByte, INT32), dataarray_R8P
    CASE ('R4')
      WRITE (unit=obj%unitNo) INT(nByte, INT32), dataarray_R4P
    CASE ('I8')
      WRITE (unit=obj%unitNo) INT(nByte, INT32), dataarray_I8P
    CASE ('I4')
      WRITE (unit=obj%unitNo) INT(nByte, INT32), dataarray_I4P
    CASE ('I2')
      WRITE (unit=obj%unitNo) INT(nByte, INT32), dataarray_I2P
    CASE ('I1')
      WRITE (unit=obj%unitNo) INT(nByte, INT32), dataarray_I1P
    END SELECT
  ELSE
    SELECT CASE (dataarray_type)
    CASE ('R8')
      content = encodeVTKDataArray(x=dataarray_R8P, fmt="BINARY")
    CASE ('R4')
      content = encodeVTKDataArray(x=dataarray_R4P, fmt="BINARY")
    CASE ('I8')
      content = encodeVTKDataArray(x=dataarray_I8P, fmt="BINARY")
    CASE ('I4')
      content = encodeVTKDataArray(x=dataarray_I4P, fmt="BINARY")
    CASE ('I2')
      content = encodeVTKDataArray(x=dataarray_I2P, fmt="BINARY")
    CASE ('I1')
      content = encodeVTKDataArray(x=dataarray_I1P, fmt="BINARY")
    END SELECT
    WRITE (unit=obj%unitNo, fmt="(A)", iostat=iostat, iomsg=iomsg, &
           ADVANCE="NO") content
#ifdef DEBUG_VER
    CALL check_iostat('writing a data array')
#endif
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE write_dataarray_on_xml

END PROCEDURE VTKFile_WriteDataArray_Appended

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch1()"
#endif

INTEGER(I4B) :: nn, iostat, n_byte

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nn = SIZE(x, dim=1)
#include "./include/VTKFile_WriteToScratch1_4.F90"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch1

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch2()"
#endif

INTEGER(I4B) :: nn, iostat, n_byte

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nn = SIZE(x, dim=1) * SIZE(x, dim=2)
#include "./include/VTKFile_WriteToScratch1_4.F90"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch2

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch3()"
#endif

INTEGER(I4B) :: nn, iostat, n_byte

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nn = SIZE(x, dim=1) * SIZE(x, dim=2) * SIZE(x, dim=3)
#include "./include/VTKFile_WriteToScratch1_4.F90"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch3

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch4()"
#endif

INTEGER(I4B) :: nn, iostat, n_byte

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nn = SIZE(x, dim=1) * SIZE(x, dim=2) * SIZE(x, dim=3) * SIZE(x, dim=4)
#include "./include/VTKFile_WriteToScratch1_4.F90"

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch4

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch5()"
#endif

INTEGER(I4B) :: n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch5

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch6()"
#endif

INTEGER(I4B) :: n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch6

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch7
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch7()"
#endif

INTEGER(I4B) :: n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch7

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch8()"
#endif

INTEGER(I4B) :: n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch8

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch9
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch9()"
#endif

INTEGER(I4B) :: n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch9

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch10
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch10()"
#endif

INTEGER(I4B) :: n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch10

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch11
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch11()"
#endif

INTEGER(I4B) :: n1, n2

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
                             SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch11

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch12
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch12()"
#endif

INTEGER(I4B) :: n1, n2

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
                             SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch12

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch13
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch13()"
#endif

INTEGER(I4B) :: n1, n2

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
                             SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch13

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch14
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch14()"
#endif

INTEGER(I4B) :: n1, n2

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
                             SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch14

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch15
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch15()"
#endif

INTEGER(I4B) :: n1, n2

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
                             SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch15

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch16
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch16()"
#endif

INTEGER(I4B) :: n1, n2

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
                             SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch16

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch17
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch17()"
#endif

INTEGER(I4B) :: n1, n2, n3

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
        n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch17

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch18
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch18()"
#endif

INTEGER(I4B) :: n1, n2, n3

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
        n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch18

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch19
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch19()"
#endif

INTEGER(I4B) :: n1, n2, n3

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
        n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch19

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch20
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch20()"
#endif

INTEGER(I4B) :: n1, n2, n3

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
        n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch20

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch21
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch21()"
#endif

INTEGER(I4B) :: n1, n2, n3

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
        n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch21

!----------------------------------------------------------------------------
!                                                             WriteToScratch
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch22
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VTKFile_WriteToScratch22()"
#endif

INTEGER(I4B) :: n1, n2, n3

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
        n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VTKFile_WriteToScratch22

END SUBMODULE DataArrayAppendedMethods
