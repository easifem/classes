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

INTEGER(I4B) :: totalData, ioerr, jj, totalTokens, kk
TYPE(String) :: aline
LOGICAL(LGT) :: isok, abool, ignoreComment0, ignoreBlank0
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

totalData = obj%GetTotalData(ignoreComment=ignoreComment0, &
                             ignoreBlank=ignoreBlank0, &
                             commentSymbol=commentSymbol, &
                             separator=separator)

CALL Initiate(obj=val, tsize=totalData)

ioerr = 0
jj = 0

abool = obj%IsOpen() .AND. .NOT. obj%IsEOF()

IF (abool) THEN

  loop1: DO

    CALL obj%ReadLine(val=aline, iostat=ioerr, iomsg=iomsg)

    IF (obj%IsEOF() .OR. ioerr .GT. 0) EXIT loop1

    isok = obj%IsValidRecord(aline=aline, ignoreComment=ignoreComment0, &
                             ignoreBlank=ignoreBlank0, &
                             commentSymbol=commentSymbol)

    IF (isok) THEN

      CALL aline%SPLIT(tokens=tokens, sep=sep0)

      totalTokens = SIZE(tokens)

      DO kk = 1, totalTokens
        val%val(jj + kk) = tokens(kk)%To_number(val_kind)
      END DO

      jj = jj + totalTokens

    END IF

  END DO loop1

  aline = ""

END IF

#ifdef DEBUG_VER
IF (ioerr .GT. 0) THEN
  CALL e%RaiseError(modName//'::'//myName//" - "// &
                    'Error reading a vector from the file (IOSTAT='// &
                    tostring(ioerr)//')!')
END IF
#endif

IF (PRESENT(iostat)) iostat = ioerr
IF (ALLOCATED(tokens)) DEALLOCATE (tokens)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
