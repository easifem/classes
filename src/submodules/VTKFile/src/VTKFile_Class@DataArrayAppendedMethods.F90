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
USE penf, ONLY: str

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           WriteDataArray
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteDataArray_Appended
CHARACTER(LEN=*), PARAMETER :: myName = "VTKFile_WriteDataArray_Appended"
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
  !!
  !! main
  !!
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

  !> rewind
  REWIND (obj%scratch)
  DO
    CALL read_dataarray_from_scratch
    IF (iostat .EQ. 0) &
      & CALL write_dataarray_on_xml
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
  !!
CONTAINS
  !!
#ifdef DEBUG_VER
SUBROUTINE check_iostat(action)
    !!
    !! Raise an error if the last input or output statement failed.
    !!
  CHARACTER(*), INTENT(IN) :: action
    !! what the statement was doing
    !!
  IF (iostat .NE. 0) &
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[INTERNAL ERROR] :: Error while '//action// &
                      ', iostat = '//TRIM(str(iostat, .TRUE.))// &
                      ' error msg :: '//TRIM(iomsg))
END SUBROUTINE check_iostat
#endif
  !!
SUBROUTINE reopen_file(isStream)
    !!
    !! Close the xml file and open it again at its end.
    !!
  LOGICAL(LGT), INTENT(IN) :: isStream
    !! if true, open it for unformatted stream access, else for
    !! formatted sequential access, as xmlFile_Open does
  CHARACTER(4096) :: filename
  CHARACTER(9) :: actionvar
    !!
  INQUIRE (unit=obj%unitNo, name=filename, action=actionvar)
  CLOSE (unit=obj%unitNo)
    !!
  IF (isStream) THEN
    OPEN (newunit=obj%unitNo, file=TRIM(filename), status='OLD', &
          access='STREAM', form='UNFORMATTED', position='APPEND', &
          action=TRIM(actionvar))
  ELSE
    OPEN (newunit=obj%unitNo, file=TRIM(filename), status='OLD', &
          access='SEQUENTIAL', form='FORMATTED', position='APPEND', &
          action=TRIM(actionvar), encoding='UTF-8')
  END IF
END SUBROUTINE reopen_file
  !!
SUBROUTINE read_dataarray_from_scratch
    !!
    !! Read the current dataaray from scratch file.
    !!
  READ (unit=obj%scratch, iostat=iostat) &
    & nByte, dataarray_type, dataarray_dim
  IF (IS_IOSTAT_END(iostat)) THEN
    RETURN
  ELSE
    IF (iostat .NE. 0) &
    & CALL e%raiseError(modName//'::'//myName//" - "// &
    & ' - Some error has occured while reading scratch file')
  END IF
    !!
    !! select case
    !!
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
    CALL e%raiseError(modName//'::'//myName//" - "// &
    & ' - Bad dataarray_type = '//dataarray_type// &
      & ' bytes = '//TRIM(str(nByte, .TRUE.))// &
      & ' dataarray dimension = '//TRIM(str(dataarray_dim, .TRUE.)))
    RETURN
  END SELECT
    !!
#ifdef DEBUG_VER
  CALL check_iostat('reading a data array from the scratch file')
#endif
    !!
END SUBROUTINE read_dataarray_from_scratch
  !!
SUBROUTINE write_dataarray_on_xml
    !!
    !! Write the current dataaray on xml file.
    !!
  CHARACTER(len=:), ALLOCATABLE :: content
    !!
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
END SUBROUTINE write_dataarray_on_xml
  !!
END PROCEDURE VTKFile_WriteDataArray_Appended

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch1
CHARACTER(LEN=*), PARAMETER :: myName = "VTKFile_WriteToScratch1"
INTEGER(I4B) :: nn, iostat, n_byte
nn = SIZE(x, dim=1)
#include "./include/VTKFile_WriteToScratch1_4.F90"
END PROCEDURE VTKFile_WriteToScratch1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch2
CHARACTER(LEN=*), PARAMETER :: myName = "VTKFile_WriteToScratch2"
INTEGER(I4B) :: nn, iostat, n_byte
nn = SIZE(x, dim=1) * SIZE(x, dim=2)
#include "./include/VTKFile_WriteToScratch1_4.F90"
END PROCEDURE VTKFile_WriteToScratch2
!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch3
CHARACTER(LEN=*), PARAMETER :: myName = "VTKFile_WriteToScratch3"
INTEGER(I4B) :: nn, iostat, n_byte
nn = SIZE(x, dim=1) * SIZE(x, dim=2) * SIZE(x, dim=3)
#include "./include/VTKFile_WriteToScratch1_4.F90"
END PROCEDURE VTKFile_WriteToScratch3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch4
CHARACTER(LEN=*), PARAMETER :: myName = "VTKFile_WriteToScratch4"
INTEGER(I4B) :: nn, iostat, n_byte
nn = SIZE(x, dim=1) * SIZE(x, dim=2) * SIZE(x, dim=3) * SIZE(x, dim=4)
#include "./include/VTKFile_WriteToScratch1_4.F90"
END PROCEDURE VTKFile_WriteToScratch4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch5
INTEGER(I4B) :: n
CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])
END PROCEDURE VTKFile_WriteToScratch5
!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch6
INTEGER(I4B) :: n
CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])
END PROCEDURE VTKFile_WriteToScratch6

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch7
INTEGER(I4B) :: n
CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])
END PROCEDURE VTKFile_WriteToScratch7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch8
INTEGER(I4B) :: n
CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])
END PROCEDURE VTKFile_WriteToScratch8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch9
INTEGER(I4B) :: n
CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])
END PROCEDURE VTKFile_WriteToScratch9

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch10
INTEGER(I4B) :: n
CALL obj%WriteToScratch(x=[(x(n), y(n), z(n), n=1, SIZE(x, dim=1))])
END PROCEDURE VTKFile_WriteToScratch10

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch11
INTEGER(I4B) :: n1, n2
CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
  & SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])
END PROCEDURE VTKFile_WriteToScratch11

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch12
INTEGER(I4B) :: n1, n2
CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
  & SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])
END PROCEDURE VTKFile_WriteToScratch12

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch13
INTEGER(I4B) :: n1, n2
CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
  & SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])
END PROCEDURE VTKFile_WriteToScratch13

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch14
INTEGER(I4B) :: n1, n2
CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
  & SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])
END PROCEDURE VTKFile_WriteToScratch14

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch15
INTEGER(I4B) :: n1, n2
CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
  & SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])
END PROCEDURE VTKFile_WriteToScratch15

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch16
INTEGER(I4B) :: n1, n2
CALL obj%WriteToScratch(x=[((x(n1, n2), y(n1, n2), z(n1, n2), n1=1, &
  & SIZE(x, dim=1)), n2=1, SIZE(x, dim=2))])
END PROCEDURE VTKFile_WriteToScratch16

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch17
INTEGER(I4B) :: n1, n2, n3
CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
  & n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])
END PROCEDURE VTKFile_WriteToScratch17

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch18
INTEGER(I4B) :: n1, n2, n3
CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
  & n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])
END PROCEDURE VTKFile_WriteToScratch18

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch19
INTEGER(I4B) :: n1, n2, n3
CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
  & n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])
END PROCEDURE VTKFile_WriteToScratch19

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch20
INTEGER(I4B) :: n1, n2, n3
CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
  & n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])
END PROCEDURE VTKFile_WriteToScratch20

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch21
INTEGER(I4B) :: n1, n2, n3
CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
  & n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])
END PROCEDURE VTKFile_WriteToScratch21

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE VTKFile_WriteToScratch22
INTEGER(I4B) :: n1, n2, n3
CALL obj%WriteToScratch(x=[(((x(n1, n2, n3), y(n1, n2, n3), z(n1, n2, n3), &
  & n1=1, SIZE(x, dim=1)), n2=1, SIZE(x, dim=2)), n3=1, SIZE(x, dim=3))])
END PROCEDURE VTKFile_WriteToScratch22

END SUBMODULE DataArrayAppendedMethods
