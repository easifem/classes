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

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: HDF5 methods of BlockMatrixField_

SUBMODULE(BlockMatrixField_Class) HDFMethods
USE MatrixFieldUtility, ONLY: Import_CheckError
USE MatrixFieldUtility, ONLY: Import_Header
USE MatrixFieldUtility, ONLY: Import_PhysicalVar
USE String_Class, ONLY: String
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BlockMatrixField_Class@HDFMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

TYPE(String) :: matrixProp
INTEGER(I4B) :: ii, trow, tcol
LOGICAL(LGT) :: isRectangle
TYPE(FEDOFPointer_), ALLOCATABLE :: rowPtrs(:), colPtrs(:)

#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = PRESENT(rowFedof) .OR. PRESENT(rowFedofs)
CALL AssertError1(isok, myName, &
                  "Either rowFedof or rowFedofs should be present")
#endif

! From MatrixFieldUtility
CALL Import_CheckError(obj=obj, hdf5=hdf5, group=group)

! From MatrixFieldUtility
CALL Import_Header(obj=obj, hdf5=hdf5, group=group, &
                   matrixProp=matrixProp, isRectangle=isRectangle)

! From MatrixFieldUtility, total physical variables of rows and columns
CALL Import_PhysicalVar(hdf5=hdf5, group=group, isRectangle=isRectangle, &
                        tvar1=trow, tvar2=tcol)

! one FEDOF pointer for each physical variable; a single FEDOF is
! used for all physical variables
IF (PRESENT(rowFedofs)) THEN
  rowPtrs = rowFedofs
ELSE IF (PRESENT(rowFedof)) THEN
  ALLOCATE (rowPtrs(trow))
  DO ii = 1, trow
    rowPtrs(ii)%ptr => rowFedof
  END DO
END IF

IF (PRESENT(colFedofs)) THEN
  colPtrs = colFedofs
ELSE IF (PRESENT(colFedof)) THEN
  ALLOCATE (colPtrs(tcol))
  DO ii = 1, tcol
    colPtrs(ii)%ptr => colFedof
  END DO
END IF

! an unallocated array counts as absent
CALL obj%MatrixField_%IMPORT( &
  hdf5=hdf5, group=group, rowFedof=rowFedof, rowFedofs=rowPtrs, &
  rowGeoFedof=rowGeoFedof, rowGeoFedofs=rowGeoFedofs, colFedof=colFedof, &
  colFedofs=colPtrs, colGeoFedof=colGeoFedof, colGeoFedofs=colGeoFedofs)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE HDFMethods
