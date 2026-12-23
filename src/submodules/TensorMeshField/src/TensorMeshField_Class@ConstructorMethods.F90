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
! summary: Implementation of the constructor methods of TensorMeshField_
!
! `Initiate_TensorMeshField_1` builds the blocks with `Initiate7` of the
! parent.
! `SetComponents` sets the rows from the tensor type and the Voigt form.

SUBMODULE(TensorMeshField_Class) ConstructorMethods
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: VoigtFormPlaneStressFull
USE VoigtUtility, ONLY: GetVoigtIndex_

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "TensorMeshField_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate_TensorMeshField_1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate_TensorMeshField_1()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: iel, nelem
INTEGER(I4B), ALLOCATABLE :: elemShape(:, :)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = tensorType .EQ. SymTensor .OR. tensorType .EQ. GeneralTensor
CALL AssertError1(isok, myName, &
                  "tensorType must be SymTensor or GeneralTensor.")

isok = voigtForm .GE. VoigtForm3D .AND. &
       voigtForm .LE. VoigtFormPlaneStressFull
CALL AssertError1(isok, myName, "voigtForm is not a VoigtForm constant.")

IF (PRESENT(voigtType)) THEN
  isok = voigtType .EQ. StressTypeVoigt .OR. &
         voigtType .EQ. StrainTypeVoigt
  CALL AssertError1(isok, myName, &
                    "voigtType must be StressTypeVoigt or StrainTypeVoigt.")
END IF

CALL AssertError2(SIZE(nips), mesh%GetTotalElements(), myName, &
                  "SIZE(nips) and the number of elements of mesh")
#endif

obj%tensorType = tensorType
obj%voigtForm = voigtForm
obj%voigtType = StressTypeVoigt
IF (PRESENT(voigtType)) obj%voigtType = voigtType
CALL obj_SetComponents(obj)

nelem = SIZE(nips)
ALLOCATE (elemShape(2, nelem))
DO iel = 1, nelem
  elemShape(1, iel) = obj%ncomp
  elemShape(2, iel) = nips(iel)
END DO

! the parent component: only the field is deallocated and built
CALL obj%MeshField_%Initiate(name=name, fieldType=TypeFieldOpt%normal, &
                             engine=engine, &
                             defineOn=TypeFieldOpt%quadrature, &
                             varType=TypeFieldOpt%space, &
                             RANK=TypeFieldOpt%vector, &
                             elemShape=elemShape, mesh=mesh)

DEALLOCATE (elemShape)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate_TensorMeshField_1

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Initiate1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! the parent component: only the field is deallocated and copied
CALL obj%MeshField_%Initiate(obj2=obj2, copyFull=copyFull, &
                             copyStructure=copyStructure, &
                             usePointer=usePointer)

CALL ResetTensorType(obj)

SELECT TYPE (obj2)
CLASS IS (TensorMeshField_)
  obj%tensorType = obj2%tensorType
  obj%voigtForm = obj2%voigtForm
  obj%voigtType = obj2%voigtType
  obj%ncomp = obj2%ncomp
  obj%isActive = obj2%isActive
END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ResetTensorType(obj)
CALL obj%MeshField_%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                      Final
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Final
CALL obj%DEALLOCATE()
END PROCEDURE obj_Final

!----------------------------------------------------------------------------
!                                                              SetComponents
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetComponents
INTEGER(I4B), PARAMETER :: rowOf(6) = [1, 2, 3, 1, 2, 1]
!! row of the tensor of each 3D Voigt position
INTEGER(I4B), PARAMETER :: colOf(6) = [1, 2, 3, 2, 3, 3]
!! column of the tensor of each 3D Voigt position

INTEGER(I4B) :: indx(6), tsize, ii, k

obj%isActive = .FALSE.
CALL GetVoigtIndex_(voigtForm=obj%voigtForm, ans=indx, tsize=tsize)

SELECT CASE (obj%tensorType)
CASE (SymTensor)
  obj%ncomp = 6
  DO ii = 1, tsize
    obj%isActive(indx(ii)) = .TRUE.
  END DO

CASE (GeneralTensor)
  ! T(i, j) is row i + 3 (j - 1), column-major
  obj%ncomp = 9
  DO ii = 1, tsize
    k = indx(ii)
    obj%isActive(rowOf(k) + 3 * (colOf(k) - 1)) = .TRUE.
    obj%isActive(colOf(k) + 3 * (rowOf(k) - 1)) = .TRUE.
  END DO

CASE DEFAULT
  obj%ncomp = 0
END SELECT
END PROCEDURE obj_SetComponents

!----------------------------------------------------------------------------
!                                                            ResetTensorType
!----------------------------------------------------------------------------

!> Default tensor type, Voigt form and Voigt type, no rows

PURE SUBROUTINE ResetTensorType(obj)
  CLASS(TensorMeshField_), INTENT(INOUT) :: obj
  !! tensor field

  obj%tensorType = SymTensor
  obj%voigtForm = VoigtForm3D
  obj%voigtType = StressTypeVoigt
  obj%ncomp = 0
  obj%isActive = .FALSE.
END SUBROUTINE ResetTensorType

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
