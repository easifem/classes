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

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Implementation of the IO methods of TensorMeshField_
!
! Each method calls the method of the parent component first. Then it
! handles the tensor type, the Voigt form and the Voigt type.

SUBMODULE(TensorMeshField_Class) IOMethods
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: Display
USE ExceptionHandler_Class, ONLY: e

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TensorMeshField_Class@IOMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Display()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%MeshField_%Display(msg=msg, unitNo=unitNo)
CALL Display(obj%tensorType, "tensorType: ", unitNo=unitNo)
CALL Display(obj%voigtForm, "voigtForm: ", unitNo=unitNo)
CALL Display(obj%voigtType, "voigtType: ", unitNo=unitNo)
CALL Display(obj%ncomp, "total components: ", unitNo=unitNo)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                                     Export
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Export
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Export()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%ncomp .GT. 0
CALL AssertError1(isok, myName, "The field has no tensor type.")
#endif

CALL obj%MeshField_%Export(hdf5=hdf5, group=group)

CALL hdf5%WRITE(dsetname=TRIM(group)//"/IntR0/tensorType", &
                vals=obj%tensorType)
CALL hdf5%WRITE(dsetname=TRIM(group)//"/IntR0/voigtForm", &
                vals=obj%voigtForm)
CALL hdf5%WRITE(dsetname=TRIM(group)//"/IntR0/voigtType", &
                vals=obj%voigtType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Export

!----------------------------------------------------------------------------
!                                                                     Import
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Import
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Import()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the parent component: only the field is deallocated and read
CALL obj%MeshField_%IMPORT(hdf5=hdf5, group=group, mesh=mesh)

CALL ReadIntR0(hdf5=hdf5, dsetname=TRIM(group)//"/IntR0/tensorType", &
               val=obj%tensorType)
CALL ReadIntR0(hdf5=hdf5, dsetname=TRIM(group)//"/IntR0/voigtForm", &
               val=obj%voigtForm)
CALL ReadIntR0(hdf5=hdf5, dsetname=TRIM(group)//"/IntR0/voigtType", &
               val=obj%voigtType)

CALL obj_SetComponents(obj)

#ifdef DEBUG_VER
CALL CheckRows(obj)
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Import

!----------------------------------------------------------------------------
!                                                                  ReadIntR0
!----------------------------------------------------------------------------

!> Read an integer dataset

SUBROUTINE ReadIntR0(hdf5, dsetname, val)
  TYPE(HDF5File_), INTENT(INOUT) :: hdf5
  !! HDF5 file, open with read permission
  CHARACTER(*), INTENT(IN) :: dsetname
  !! path of the dataset
  INTEGER(I4B), INTENT(OUT) :: val
  !! value of the dataset

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadIntR0()"
  LOGICAL(LGT) :: isok

  isok = hdf5%PathExists(dsetname)
  CALL AssertError1(isok, myName, dsetname//" is not found.")
#endif

  CALL hdf5%READ(dsetname=dsetname, vals=val)
END SUBROUTINE ReadIntR0

!----------------------------------------------------------------------------
!                                                                  CheckRows
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
!> Debug check of IMPORT: the blocks have the rows of the tensor type

SUBROUTINE CheckRows(obj)
  CLASS(TensorMeshField_), INTENT(IN) :: obj
  !! tensor field

  CHARACTER(*), PARAMETER :: myName = "CheckRows()"
  INTEGER(I4B) :: s(fevaropt%maxRank), ssize
  LOGICAL(LGT) :: isok

  isok = obj%ncomp .GT. 0
  CALL AssertError1(isok, myName, &
                    "tensorType should be SymTensor or GeneralTensor.")

  CALL AssertError2(obj%GetTotalShape(), 2, myName, &
                    "a=size of the shape of a block, b=2")

  IF (obj%GetTotalElements() .EQ. 0) RETURN

  CALL obj%GetShape(globalElement=1, islocal=math%yes, ans=s, tsize=ssize)
  CALL AssertError2(s(1), obj%ncomp, myName, &
                    "a=rows of the blocks, b=rows of the tensor type")
END SUBROUTINE CheckRows
#endif

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE IOMethods
