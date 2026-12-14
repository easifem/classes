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

SUBMODULE(Vector_Class) ConstructorMethods
USE DOF_Method, ONLY: DOF_Deallocate => DEALLOCATE
USE DOF_Method, ONLY: DOF_Initiate => Initiate
USE GlobalData, ONLY: FMT_DOF
USE ReallocateUtility, ONLY: Reallocate
USE RealVector_Method, ONLY: RealVector_Deallocate => DEALLOCATE
USE RealVector_Method, ONLY: RealVector_Initiate => Initiate
USE RealVector_Method, ONLY: SIZE
USE String_Class, ONLY: ADJUSTL
USE String_Class, ONLY: LEN_TRIM
USE String_Class, ONLY: String
USE String_Class, ONLY: TRIM

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Vector_Class@ConstructorMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                        CheckEssentialParam
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_checkEssentialParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_checkEssentialParam()"
INTEGER(I4B) :: data_dim, ierr, ii, data_size
INTEGER(I4B), ALLOCATABLE :: data_shape(:)
CHARACTER(:), ALLOCATABLE :: char_var
TYPE(String) :: bigName
TYPE(String), ALLOCATABLE :: names(:)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
IF (.NOT. param%isPresent(key="tNodes")) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ARG ERROR] :: tNodes should be present in param')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

data_dim = param%getDimensions(key="tNodes")
IF (data_dim .NE. 1) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ARG ERROR] :: tNodes should be a vector of integer')
END IF

ierr = param%getShape(key="tNodes", shape=data_shape)

IF (.NOT. param%isPresent(key="names")) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ARG ERROR] :: names should be present in param')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

data_size = param%DataSizeInBytes(key="names")
ALLOCATE (CHARACTER(data_size) :: char_var)
ierr = param%get(key="names", VALUE=char_var)
bigName = String(TRIM(char_var))
CALL bigName%split(tokens=names, sep=',')

IF (data_shape(1) .NE. SIZE(names)) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
                    '[ARG ERROR] :: the number of names is not the '// &
                    'size of tNodes')
END IF

DO ii = 1, SIZE(names)
  names(ii) = TRIM(ADJUSTL(names(ii)))
  IF (LEN_TRIM(names(ii)) .NE. 1) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[ARG ERROR] :: the name of a physical variable '// &
                      'should be a single character, found: '// &
                      TRIM(names(ii)))
  END IF
END DO

IF (ALLOCATED(char_var)) DEALLOCATE (char_var)
IF (ALLOCATED(names)) DEALLOCATE (names)
IF (ALLOCATED(data_shape)) DEALLOCATE (data_shape)
CALL bigName%Free()
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_checkEssentialParam

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_Initiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_Initiate()"
#endif
INTEGER(I4B) :: ierr, data_size, ii, storageFMT
INTEGER(I4B), ALLOCATABLE :: tNodes(:), data_shape(:), &
                             spaceCompo(:), timeCompo(:)
CHARACTER(:), ALLOCATABLE :: char_var
CHARACTER(1), ALLOCATABLE :: names_char(:)
TYPE(String) :: bigName
TYPE(String), ALLOCATABLE :: names(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%checkEssentialParam(param)

ierr = param%getShape(key="tNodes", shape=data_shape)
ALLOCATE (tNodes(data_shape(1)))
ierr = param%get(key="tNodes", VALUE=tNodes)

data_size = param%DataSizeInBytes(key="names")
ALLOCATE (CHARACTER(data_size) :: char_var)
ierr = param%get(key="names", VALUE=char_var)
bigName = String(TRIM(char_var))
CALL bigName%split(tokens=names, sep=',')

ALLOCATE (names_char(SIZE(names)))
DO ii = 1, SIZE(names)
  names_char(ii) (1:1) = TRIM(ADJUSTL(names(ii)))
END DO

IF (param%isPresent(key="spaceCompo")) THEN
  ierr = param%getShape(key="spaceCompo", shape=data_shape)
  ALLOCATE (spaceCompo(data_shape(1)))
  ierr = param%get(key="spaceCompo", VALUE=spaceCompo)
ELSE
  CALL Reallocate(spaceCompo, SIZE(names))
  spaceCompo = 1
END IF

IF (param%isPresent(key="timeCompo")) THEN
  ierr = param%getShape(key="timeCompo", shape=data_shape)
  ALLOCATE (timeCompo(data_shape(1)))
  ierr = param%get(key="timeCompo", VALUE=timeCompo)
ELSE
  CALL Reallocate(timeCompo, SIZE(names))
  timeCompo = 1
END IF

IF (param%isPresent(key="storageFMT")) THEN
  ierr = param%get(key="storageFMT", VALUE=storageFMT)
ELSE
  storageFMT = FMT_DOF
END IF

CALL DOF_Initiate(obj=obj%dof, tNodes=tNodes, names=names_char, &
                  spaceCompo=spaceCompo, timeCompo=timeCompo, &
                  storageFMT=storageFMT)

CALL RealVector_Initiate(obj%realVec, obj%dof)

obj%isInitiated = .TRUE.
obj%tSize = SIZE(obj%realVec)

IF (ALLOCATED(tNodes)) DEALLOCATE (tNodes)
IF (ALLOCATED(data_shape)) DEALLOCATE (data_shape)
IF (ALLOCATED(spaceCompo)) DEALLOCATE (spaceCompo)
IF (ALLOCATED(timeCompo)) DEALLOCATE (timeCompo)
IF (ALLOCATED(names_char)) DEALLOCATE (names_char)
IF (ALLOCATED(names)) DEALLOCATE (names)
IF (ALLOCATED(char_var)) DEALLOCATE (char_var)
CALL bigName%Free()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_Initiate

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%tSize = 0_I4B
obj%isInitiated = .FALSE.
CALL RealVector_Deallocate(obj%realvec)
CALL DOF_Deallocate(obj%dof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_Deallocate

!----------------------------------------------------------------------------
!                                                                     Final
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_Final
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_Final()"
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
END PROCEDURE vec_Final

!----------------------------------------------------------------------------
!                                                                     Vector
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_Constructor1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_Constructor1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ans%Initiate(param)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_Constructor1

!----------------------------------------------------------------------------
!                                                             Vector_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE vec_Constructor_1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "vec_Constructor_1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ALLOCATE (ans)
CALL ans%Initiate(param)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE vec_Constructor_1

END SUBMODULE ConstructorMethods
