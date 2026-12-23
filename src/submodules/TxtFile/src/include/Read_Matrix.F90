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

INTEGER(I4B) :: totalRecords(2), ii, ioerr, mm, kk
LOGICAL(LGT) :: isok, abool, ignoreComment0, ignoreBlank0
TYPE(String) :: aline
TYPE(String), ALLOCATABLE :: tokens(:)
CHARACTER(:), ALLOCATABLE :: sep0

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

sep0 = obj%separator
IF (PRESENT(separator)) sep0 = separator

! Comment and blank lines hold no data, so skip them by default
ignoreComment0 = .TRUE.
IF (PRESENT(ignoreComment)) ignoreComment0 = ignoreComment
ignoreBlank0 = .TRUE.
IF (PRESENT(ignoreBlank)) ignoreBlank0 = ignoreBlank

totalRecords = obj%GetTotalDataBounds(ignoreComment=ignoreComment0, &
                                      ignoreBlank=ignoreBlank0, &
                                      commentSymbol=commentSymbol, &
                                      separator=separator)

CALL Reallocate(val, totalRecords(1), totalRecords(2))

ioerr = 0
ii = 0

abool = obj%IsOpen() .AND. .NOT. obj%IsEOF()

IF (abool) THEN

  readLoop: DO

    CALL obj%ReadLine(val=aline, iostat=ioerr, iomsg=iomsg)

    IF (obj%IsEOF() .OR. ioerr .GT. 0) EXIT readLoop

    isok = obj%IsValidRecord(aline=aline, ignoreComment=ignoreComment0, &
                             ignoreBlank=ignoreBlank0, &
                             commentSymbol=commentSymbol)

    IF (isok) THEN

      CALL aline%Split(tokens=tokens, sep=sep0)
      ii = ii + 1
      mm = SIZE(tokens)

      DO kk = 1, mm
        val(ii, kk) = tokens(kk)%To_number(val_kind)
      END DO

    END IF

  END DO readLoop

  aline = ""

END IF

#ifdef DEBUG_VER
IF (ioerr .GT. 0) THEN
  CALL e%RaiseError(modName//'::'//myName//" - "// &
                    'Error reading a matrix from the file (IOSTAT='// &
                    tostring(ioerr)//')!')
END IF
#endif

IF (PRESENT(iostat)) iostat = ioerr
IF (ALLOCATED(tokens)) DEALLOCATE (tokens)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
