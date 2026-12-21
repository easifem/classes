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

MODULE MatrixFieldUtility
USE AbstractField_Class, ONLY: AbstractField_
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: math => TypeMathOpt
USE CSRMatrix_Method, ONLY: GetDOFPointer
USE CSRMatrix_Method, ONLY: OPERATOR(.MatrixProp.)
USE Display_Method, ONLY: ToString
USE DOF_Method, ONLY: OPERATOR(.Names.)
USE DOF_Method, ONLY: OPERATOR(.SpaceComponents.)
USE DOF_Method, ONLY: OPERATOR(.TimeComponents.)
USE DOF_Method, ONLY: OPERATOR(.tNames.)
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MatrixField_Class, ONLY: MatrixField_
USE String_Class, ONLY: String
IMPLICIT NONE

PRIVATE
PUBLIC :: Export_CheckError
PUBLIC :: Import_CheckError
PUBLIC :: Export_Header
PUBLIC :: Import_Header
PUBLIC :: Export_PhysicalVar
PUBLIC :: Import_PhysicalVar

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "MatrixFieldUtility.F90"
#endif

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Reads the number of physical variables of the rows and the columns.
! Export_PhysicalVar writes them.
SUBROUTINE Import_PhysicalVar(hdf5, group, isRectangle, tvar1, tvar2)
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  !! HDF5 file, open in read mode
  CHARACTER(*), INTENT(IN) :: group
  !! group of the matrix field in the HDF5 file
  LOGICAL(LGT), INTENT(IN) :: isRectangle
  !! true for a rectangle matrix: the rows and the columns have their
  !! own groups, group/ivar and group/jvar
  INTEGER(I4B), INTENT(OUT) :: tvar1
  !! total physical variables of the rows
  INTEGER(I4B), INTENT(OUT) :: tvar2
  !! total physical variables of the columns

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Import_PhysicalVar()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  IF (isRectangle) THEN
    CALL ReadTotalVar(TRIM(group)//"/ivar", tvar1)
    CALL ReadTotalVar(TRIM(group)//"/jvar", tvar2)
  ELSE
    CALL ReadTotalVar(TRIM(group), tvar1)
    tvar2 = tvar1
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

CONTAINS

  SUBROUTINE ReadTotalVar(prefix, ans)
    CHARACTER(*), INTENT(IN) :: prefix
    !! group that holds tPhysicalVarNames
    INTEGER(I4B), INTENT(OUT) :: ans
    !! total physical variables

#ifdef DEBUG_VER
    LOGICAL(LGT) :: isok

    isok = hdf5%pathExists(prefix//"/tPhysicalVarNames")
    CALL AssertError1(isok, myName, &
                      prefix//"/tPhysicalVarNames should be present")
#endif

    CALL hdf5%READ(dsetname=prefix//"/tPhysicalVarNames", vals=ans)
  END SUBROUTINE ReadTotalVar

END SUBROUTINE Import_PhysicalVar

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Import_Header(obj, hdf5, group, matrixProp, isRectangle)
  CLASS(MatrixField_), INTENT(INOUT) :: obj
  !! matrix field, not used, kept for dispatch
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  !! HDF5 file, open in read mode
  CHARACTER(*), INTENT(IN) :: group
  !! group in the HDF5 file
  TYPE(String), INTENT(INOUT) :: matrixProp
  !! matrix property read from group/matrixProp
  LOGICAL(LGT), INTENT(OUT) :: isRectangle
  !! read from group/isRectangle; default .FALSE.

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Import_Header()"
#endif
  TYPE(String) :: dsetname
  LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! matrixProp
  dsetname = TRIM(group)//"/matrixProp"
#ifdef DEBUG_VER
  isok = hdf5%pathExists(dsetname%Chars())
  CALL AssertError1(isok, myName, &
                    dsetname//" should be present.")
#endif
  CALL hdf5%READ(dsetname=dsetname%Chars(), vals=matrixProp)

  ! isRectangle
  dsetname = TRIM(group)//"/isRectangle"
  isRectangle = math%no
  isok = hdf5%pathExists(dsetname%Chars())
  IF (isok) THEN
    CALL hdf5%READ(dsetname=dsetname%Chars(), vals=isRectangle)
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Import_Header

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Import_CheckError(obj, hdf5, group)
  CLASS(MatrixField_), INTENT(INOUT) :: obj
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Import_CheckError()"
  LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  isok = .NOT. obj%IsInitiated()
  CALL AssertError1(isok, myName, &
                    'The instance of MatrixField_ is already initiated')
#endif

#ifdef DEBUG_VER
  isok = hdf5%isOpen()
  CALL AssertError1(isok, myName, &
                    'HDF5 file is not opened')
#endif

#ifdef DEBUG_VER
  isok = hdf5%isRead()
  CALL AssertError1(isok, myName, &
                    'HDF5 file does not have read permission')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Import_CheckError

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Export_CheckError(obj, hdf5, group)
  CLASS(MatrixField_), INTENT(INOUT) :: obj
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Export_CheckError()"
  LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  isok = obj%IsInitiated()
  CALL AssertError1(isok, myName, &
                    'The instance of MatrixField_ is not initiated')
#endif

#ifdef DEBUG_VER
  isok = hdf5%isOpen()
  CALL AssertError1(isok, myName, &
                    'HDF5 file is not opened')
#endif

#ifdef DEBUG_VER
  isok = hdf5%isWrite()
  CALL AssertError1(isok, myName, &
                    'HDF5 file does not have write permission')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Export_CheckError

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE Export_Header(obj, hdf5, group, dname, matprop)
  CLASS(MatrixField_), INTENT(INOUT) :: obj
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  CHARACTER(*), INTENT(IN) :: group
  TYPE(String), INTENT(INOUT) :: dname
  TYPE(String), INTENT(INOUT) :: matprop

  !internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Export_Header()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! isPmatInitiated
  dname = TRIM(group)//"/isPmatInitiated"
  CALL hdf5%WRITE(dsetname=TRIM(dname%chars()), &
                  vals=obj%isPmatInitiated)

  ! isRectangle
  dname = TRIM(group)//"/isRectangle"
  CALL hdf5%WRITE(dsetname=TRIM(dname%chars()), &
                  vals=obj%isRectangle)

  ! matrixProp
  dname = TRIM(group)//"/matrixProp"
  matprop = STRING(.MatrixProp. obj%mat)
  CALL hdf5%WRITE(dsetname=TRIM(dname%chars()), &
                  vals=matprop)

  ! physical variables from MatrixFieldUtility
  CALL Export_PhysicalVar(obj=obj, hdf5=hdf5, group=group)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE Export_Header

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Writes the physical variables of the rows and the columns. A rectangle
! matrix writes the rows to group/ivar and the columns to group/jvar. The
! rows and the columns of a square matrix are the same, so they are
! written once, to group.
SUBROUTINE Export_PhysicalVar(obj, hdf5, group)
  CLASS(MatrixField_), INTENT(INOUT) :: obj
  !! matrix field
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  !! HDF5 file, open in write mode
  CHARACTER(*), INTENT(IN) :: group
  !! group of the matrix field in the HDF5 file

  ! internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "Export_PhysicalVar()"
#endif
  TYPE(DOF_), POINTER :: dofobj

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dofobj => GetDOFPointer(obj%mat, 1)

  IF (obj%isRectangle) THEN
    CALL WriteDOF(TRIM(group)//"/ivar")
    dofobj => GetDOFPointer(obj%mat, 2)
    CALL WriteDOF(TRIM(group)//"/jvar")
  ELSE
    CALL WriteDOF(TRIM(group))
  END IF

  NULLIFY (dofobj)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

CONTAINS

  SUBROUTINE WriteDOF(prefix)
    CHARACTER(*), INTENT(IN) :: prefix
    !! group where the physical variables of dofobj are written

    INTEGER(I4B) :: ii, tvar

    tvar = .tNames.dofobj
    CALL hdf5%WRITE(dsetname=prefix//"/tPhysicalVarNames", vals=tvar)

    DO ii = 1, tvar
      CALL hdf5%WRITE(dsetname=prefix//"/physicalVarName"//ToString(ii), &
                      vals=STRING(dofobj.Names.ii))
    END DO

    CALL hdf5%WRITE(dsetname=prefix//"/spaceCompo", &
                    vals=(.SpaceComponents.dofobj))

    CALL hdf5%WRITE(dsetname=prefix//"/timeCompo", &
                    vals=(.TimeComponents.dofobj))
  END SUBROUTINE WriteDOF

END SUBROUTINE Export_PhysicalVar

!----------------------------------------------------------------------------
!                                                              Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END MODULE MatrixFieldUtility
