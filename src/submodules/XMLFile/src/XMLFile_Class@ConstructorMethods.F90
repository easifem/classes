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

SUBMODULE(XMLFile_Class) ConstructorMethods
USE BaseMethod
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "XMLFile_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlFile_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlFile_Initiate()"
#endif
TYPE(String) :: fpath, fname, fext, mode_in, file_
LOGICAL(LGT) :: exists

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

!
! check
!
#ifdef DEBUG_VER
IF (obj%isInitiated) THEN
  CALL e%RaiseError(modName//'::'//myName//" - "// &
    & ' - xmlFile '//obj%getFileName()// &
    & ' is already initialized!')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif
!

file_ = TRIM(filename)
IF (file_%SCAN(CHAR_SLASH) .EQ. 0_I4B) THEN
  fpath = "."//CHAR_SLASH
ELSE
  fpath = file_%basedir(sep=CHAR_SLASH)//CHAR_SLASH
END IF
fext = file_%extension()
fname = file_%basename(extension=fext%chars(), sep=CHAR_SLASH)

CALL obj%setFilePath(fpath)
CALL obj%setFileName(fname)
CALL obj%setFileExt(fext)
!
! MODE
!
mode_in = mode
mode_in = mode_in%upper()
SELECT CASE (TRIM(mode_in%chars()))
CASE ("READ")
  INQUIRE (FILE=filename, EXIST=exists)
  IF (exists) THEN
    CALL obj%setWriteStat(.FALSE.)
    CALL obj%setReadStat(.TRUE.)
#ifdef DEBUG_VER
  ELSE
    CALL e%RaiseError(modName//'::'//myName//" - "// &
      & ' - XML file '//filename//' is being opened with '// &
      & 'mode READ but does not exist.')
#endif
  END IF
CASE ("WRITE")
  INQUIRE (FILE=filename, EXIST=exists)
  IF (exists) THEN
    CALL obj%setWriteStat(.TRUE.)
    CALL obj%setReadStat(.FALSE.)
#ifdef DEBUG_VER
  ELSE
    CALL e%RaiseError(modName//'::'//myName// &
      & ' - XML file '//filename//' is being opened with '// &
      & 'mode WRITE but does not exist.')
#endif
  END IF
CASE ("OVERWRITE")
  INQUIRE (FILE=filename, EXIST=exists)
  IF (exists) THEN
    CALL obj%setWriteStat(.TRUE.)
    CALL obj%setOverwriteStat(.TRUE.)
    CALL obj%setReadStat(.TRUE.)
#ifdef DEBUG_VER
  ELSE
    CALL e%RaiseError(modName//'::'//myName// &
      & ' - XML file '//filename//' is being opened with '// &
      & 'mode OVERWRITE but does not exist.')
#endif
  END IF
CASE ("NEW")
  CALL obj%setWriteStat(.TRUE.)
  CALL obj%setReadStat(.TRUE.)
  CALL obj%setNewStat(.TRUE.)
  CALL obj%setOverwriteStat(.TRUE.)
CASE DEFAULT
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//" - "// &
    & ' - Unrecognized access mode.')
#endif
END SELECT
obj%fullname = TRIM(filename)
ALLOCATE (obj%root)
obj%isInitiated = .TRUE.

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlFile_Initiate

!----------------------------------------------------------------------------
!                                                           Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlFile_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlFile_Deallocate()"
#endif
LOGICAL(LGT) :: bool

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

!>
IF (ASSOCIATED(obj%root)) THEN
  CALL obj%root%DEALLOCATE()
  DEALLOCATE (obj%root)
END IF
!>
IF (obj%isInitiated) THEN
  !Logical to close or delete the file.
  IF (PRESENT(delete)) THEN
    bool = delete
  ELSE
    bool = .FALSE.
  END IF
  IF (bool) THEN
    CALL obj%delete()
  ELSE
    CALL obj%CLOSE()
  END IF
END IF
! The flags can be set before Initiate, so always reset the components
obj%isInitiated = .FALSE.
obj%newstat = .FALSE.
obj%fullname = ''
obj%unitno = -1
obj%overwriteStat = .FALSE.
obj%version = 1.0_DFP
obj%encoding = 'UTF-8'
obj%standalone = .FALSE.
obj%style_sheet = ''
CALL AbstractFileDeallocate(obj)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlFile_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlFile_Final
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlFile_Final()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlFile_Final

!----------------------------------------------------------------------------
!                                                                       Open
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlFile_Open
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlFile_Open()"
#endif
CHARACTER(7) :: statusvar
CHARACTER(10) :: accessvar
CHARACTER(11) :: formvar
CHARACTER(9) :: actionvar
INTEGER(I4B) :: ierr
TYPE(String) :: fpath

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

!
! check
!
#ifdef DEBUG_VER
IF (.NOT. obj%isInitiated) THEN
  CALL e%RaiseError(modName//'::'//myName//" - "// &
    & ' - The xmlFile is not initiated.')
END IF
#endif
!
! isOpen
!
#ifdef DEBUG_VER
IF (obj%isOpen()) THEN
  CALL e%RaiseError(modName//'::'//myName//" - "// &
                    ' - File is already open!')
END IF
#endif
!
IF (.NOT. obj%newstat) THEN
  statusvar = 'OLD'
ELSE
  IF (obj%overwriteStat) THEN
    statusvar = 'REPLACE'
  ELSE
    statusvar = 'NEW'
  END IF
END IF
!
IF (TRIM(statusvar) .NE. 'OLD') THEN
  fpath = obj%getFilePath()
  ierr = system_mkdir(fpath//'', RWX_U)
#ifdef DEBUG_VER
  IF (ierr .NE. 0_I4B .AND. ierr .NE. -1_I4B) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
      & 'error occured while creating the directory')
  END IF
#endif
END IF
!
!
! FORM clause value
!
IF (obj%isFormatted()) THEN
  formvar = 'FORMATTED'
ELSE
  formvar = 'UNFORMATTED'
END IF
!ACCESS clause value
accessvar = 'SEQUENTIAL'
!ACTION clause value
IF (obj%isRead() .AND. .NOT. obj%isWrite()) THEN
  actionvar = 'READ'
ELSE IF (.NOT. obj%isRead() .AND. obj%isWrite()) THEN
  actionvar = 'WRITE'
ELSE IF (obj%isRead() .AND. obj%isWrite()) THEN
  actionvar = 'READWRITE'
END IF
! obj%encoding is the name in the XML declaration. It can be US-ASCII,
! which ENCODING= does not accept. ASCII is a subset of UTF-8.
OPEN ( &
  & NEWUNIT=obj%unitNo, FILE=TRIM(obj%fullname%chars()), &
  & STATUS=statusvar, ACCESS=accessvar, &
  & FORM=formvar, ACTION=actionvar, ENCODING='UTF-8', &
  & IOSTAT=ierr)
!
IF (ierr == 0) THEN
  CALL obj%setOpenStat(.TRUE.)
ELSE
#ifdef DEBUG_VER
  CALL e%RaiseError(modName//'::'//myName//" - "// &
    & ' - Trouble opening file!')
#endif
  CALL obj%setOpenStat(.FALSE.)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlFile_Open

!----------------------------------------------------------------------------
!                                                                      Close
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlFile_Close
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlFile_Close()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

!>
IF (obj%isOpen()) THEN
  CLOSE (obj%unitNo, IOSTAT=ierr)
  IF (ierr .EQ. 0) THEN
    CALL obj%setOpenStat(.FALSE.)
#ifdef DEBUG_VER
  ELSE
    CALL e%RaiseError(modName//'::'//myName//" - "// &
      & ' - trouble closing file!')
#endif
  END IF
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlFile_Close

!----------------------------------------------------------------------------
!                                                                    Delete
!----------------------------------------------------------------------------

MODULE PROCEDURE xmlFile_Delete
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "xmlFile_Delete()"
#endif
INTEGER(I4B) :: ierr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isOpen()) THEN
  CLOSE (obj%unitNo, STATUS='DELETE', IOSTAT=ierr)
ELSE
  CALL obj%OPEN()
  CLOSE (obj%unitNo, STATUS='DELETE', IOSTAT=ierr)
END IF
IF (ierr == 0) THEN
  CALL obj%setOpenStat(.FALSE.)
#ifdef DEBUG_VER
ELSE
  CALL e%RaiseError(modName//'::'//myName//" - "// &
    & ' - trouble closing file!')
#endif
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE xmlFile_Delete

END SUBMODULE ConstructorMethods
