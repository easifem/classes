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

SUBMODULE(CSVFile_Class) ReadMethods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                              addSurrogate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_CSVFileRead
CHARACTER(LEN=*), PARAMETER :: myName = "obj_CSVFileRead"
INTEGER(I4B) :: ioerr, trecords, nrows, ncols, irow, ii, jj, ntokens
LOGICAL(LGT) :: isSkipRows
TYPE(String) :: aline
TYPE(String), ALLOCATABLE :: tokens(:)
CHARACTER(LEN=maxStrLen) :: iomsg

!! check
IF (.NOT. obj%isOpen() .OR. obj%isEOF()) THEN
  CALL e%raiseError(modName//'::'//myName//' - '// &
    & 'Either CSVfile is not opened or end of file!')
  RETURN
END IF

isSkipRows = ALLOCATED(obj%skipRows)

! total number of lines in the file, comments and blank lines included
trecords = obj%getTotalRecords()

! First pass: count the data rows with the same tests as the read loop
nrows = 0
countLoop: DO ii = 1, trecords
  CALL obj%readLine(val=aline, iostat=ioerr, iomsg=iomsg)

  IF (.NOT. obj%isValidRecord(aline=aline, &
                              ignoreComment=.TRUE., &
                              ignoreBlank=.TRUE., &
                              commentSymbol=obj%comment)) CYCLE countLoop

  IF (ii .EQ. obj%headerIndx) CYCLE countLoop

  IF (isSkipRows) THEN
    IF (ANY(ii .EQ. obj%skipRows)) CYCLE countLoop
  END IF

  nrows = nrows + 1
END DO countLoop

obj%nrows = nrows

CALL obj%REWIND()

irow = 0
ioerr = 0

! Second pass: store the header and the data rows
lineLoop: DO ii = 1, trecords

  CALL obj%readLine(val=aline, &
                    iostat=ioerr, &
                    iomsg=iomsg)
  ! skip comment lines and blank lines
  IF (.NOT. obj%isValidRecord(aline=aline, &
                              ignoreComment=.TRUE., &
                              ignoreBlank=.TRUE., &
                              commentSymbol=obj%comment)) CYCLE lineLoop

  IF (ioerr .GT. 0) THEN
    CALL e%raiseError(modName//'::'//myName//' - '// &
                      'Error occured while reading line = '// &
                      tostring(ii)//" message = "//TRIM(iomsg))
    RETURN
  END IF

  ! the header row is read even when it is in skipRows
  IF (isSkipRows .AND. ii .NE. obj%headerIndx) THEN
    IF (ANY(ii .EQ. obj%skipRows)) CYCLE lineLoop
  END IF

  ! A blank separator keeps the old behaviour: runs of blanks are one
  ! separator. Any other separator gives one cell between two
  ! separators, so `1,,3` has three cells and the second one is empty.
  IF (obj%separator .EQ. " ") THEN
    CALL aline%split(tokens=tokens, sep=obj%separator)
  ELSE
    CALL SplitCells(line=aline%chars(), sep=obj%separator, tokens=tokens)
  END IF

  IF (.NOT. ALLOCATED(tokens)) CYCLE lineLoop

  IF (.NOT. ALLOCATED(obj%DATA)) THEN
    ncols = SIZE(tokens)
    obj%ncols = ncols
    ALLOCATE (obj%DATA(nrows, ncols))
    IF (obj%headerIndx .NE. 0) THEN
      ALLOCATE (obj%header(ncols))
      ! stays empty if headerIndx is a comment, a blank line or not in file
      DO jj = 1, ncols
        obj%header(jj) = ""
      END DO
    END IF
  END IF

  ntokens = MIN(SIZE(tokens), obj%ncols)

  IF (ii .EQ. obj%headerIndx) THEN

    DO jj = 1, ntokens
      obj%header(jj) = tokens(jj)
    END DO

    ! a short row gets empty cells
    DO jj = ntokens + 1, obj%ncols
      obj%header(jj) = ""
    END DO

  ELSE

    irow = irow + 1
    IF (irow .GT. nrows) EXIT lineLoop

    DO jj = 1, ntokens
      obj%DATA(irow, jj) = tokens(jj)
    END DO

    ! a short row gets empty cells
    DO jj = ntokens + 1, obj%ncols
      obj%DATA(irow, jj) = ""
    END DO

  END IF

END DO lineLoop

IF (PRESENT(iostat)) iostat = ioerr
IF (ALLOCATED(tokens)) DEALLOCATE (tokens)

END PROCEDURE obj_CSVFileRead

!----------------------------------------------------------------------------
!                                                                SplitCells
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Splits a line into cells without merging separators.
!
! A line with `n` separators gives `n+1` cells. Two separators in a row
! give an empty cell, so `1,,3` gives `1`, an empty cell and `3`.

SUBROUTINE SplitCells(line, sep, tokens)
  CHARACTER(*), INTENT(IN) :: line
  !! line to split
  CHARACTER(1), INTENT(IN) :: sep
  !! separator
  TYPE(String), ALLOCATABLE, INTENT(INOUT) :: tokens(:)
  !! cells of the line

  INTEGER(I4B) :: ncells, ii, istart, icell

  ncells = 1
  DO ii = 1, LEN(line)
    IF (line(ii:ii) .EQ. sep) ncells = ncells + 1
  END DO

  IF (ALLOCATED(tokens)) DEALLOCATE (tokens)
  ALLOCATE (tokens(ncells))

  istart = 1
  icell = 0
  DO ii = 1, LEN(line)
    IF (line(ii:ii) .EQ. sep) THEN
      icell = icell + 1
      tokens(icell) = line(istart:ii - 1)
      istart = ii + 1
    END IF
  END DO

  tokens(ncells) = line(istart:)

END SUBROUTINE SplitCells

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ReadMethods
