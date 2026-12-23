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
! summary: Implementation of the set methods of TensorMeshField_
!
! Both methods build the block of an element, set the inactive rows to
! zero and call `SetElementValue` of the parent.

SUBMODULE(TensorMeshField_Class) SetMethods
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: StrainTypeVoigt
USE GlobalData, ONLY: VoigtFormAxisymmetric
USE VoigtUtility, ONLY: VoigtStrainFromGradient

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TensorMeshField_Class@SetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                           SetElementTensor
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElementTensor
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElementTensor()"
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%ncomp .GT. 0
CALL AssertError1(isok, myName, "The field has no tensor type.")
CALL AssertError3(obj%ncomp, SIZE(val, 1), myName, &
                  "a=number of rows, b=SIZE(val, 1)")
#endif

BLOCK
  REAL(DFP) :: w(obj%ncomp, SIZE(val, 2))

  w = val(1:obj%ncomp, :)
  CALL ZeroInactive(obj=obj, val=w)
  CALL obj%SetElementValue(globalElement=globalElement, islocal=islocal, &
                           val=w)
END BLOCK

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetElementTensor

!----------------------------------------------------------------------------
!                                                     SetElementFromGradient
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetElementFromGradient
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetElementFromGradient()"
#endif

INTEGER(I4B) :: s(fevaropt%maxRank), ssize, ncol
LOGICAL(LGT) :: isLocalNumber

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isLocalNumber = math%no
IF (PRESENT(islocal)) isLocalNumber = islocal

CALL obj%GetShape(globalElement=globalElement, islocal=isLocalNumber, &
                  ans=s, tsize=ssize)
ncol = s(2)

#ifdef DEBUG_VER
CALL CheckGradient(obj=obj, grad=grad, nsd=nsd, ncol=ncol)
#endif

BLOCK
  REAL(DFP) :: w(obj%ncomp, MAX(ncol, 1))

  IF (obj%tensorType .EQ. GeneralTensor) THEN
    CALL DeformationGradient(grad=grad, nsd=nsd, ncol=ncol, ans=w)
  ELSE
    CALL SmallStrain(grad=grad, nsd=nsd, ncol=ncol, ans=w)
  END IF

  CALL ZeroInactive(obj=obj, val=w)
  CALL obj%SetElementValue(globalElement=globalElement, &
                           islocal=isLocalNumber, val=w)
END BLOCK

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetElementFromGradient

!----------------------------------------------------------------------------
!                                                               ZeroInactive
!----------------------------------------------------------------------------

!> Set the rows of the inactive components to zero

PURE SUBROUTINE ZeroInactive(obj, val)
  CLASS(TensorMeshField_), INTENT(IN) :: obj
  !! tensor field
  REAL(DFP), INTENT(INOUT) :: val(:, :)
  !! tensors in `val(1:ncomp, :)`

  INTEGER(I4B) :: ii

  row_loop: DO ii = 1, obj%ncomp
    IF (obj%isActive(ii)) CYCLE row_loop
    val(ii, :) = math%zero
  END DO row_loop
END SUBROUTINE ZeroInactive

!----------------------------------------------------------------------------
!                                                        DeformationGradient
!----------------------------------------------------------------------------

!> Deformation gradients F = I + grad of `ncol` points, column-major

PURE SUBROUTINE DeformationGradient(grad, nsd, ncol, ans)
  REAL(DFP), INTENT(IN) :: grad(:, :, :)
  !! displacement gradients, `grad(1:nsd, 1:nsd, 1:ncol)`
  INTEGER(I4B), INTENT(IN) :: nsd
  !! number of spatial dimensions
  INTEGER(I4B), INTENT(IN) :: ncol
  !! number of points
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! `ans(1:9, ip)` is F at point `ip`

  REAL(DFP) :: f(3, 3)
  INTEGER(I4B) :: ip

  ip_loop: DO ip = 1, ncol
    f = math%eye3
    f(1:nsd, 1:nsd) = f(1:nsd, 1:nsd) + grad(1:nsd, 1:nsd, ip)
    ans(1:9, ip) = RESHAPE(f, [9])
  END DO ip_loop
END SUBROUTINE DeformationGradient

!----------------------------------------------------------------------------
!                                                                SmallStrain
!----------------------------------------------------------------------------

!> Small strains of `ncol` points, engineering shear entries

PURE SUBROUTINE SmallStrain(grad, nsd, ncol, ans)
  REAL(DFP), INTENT(IN) :: grad(:, :, :)
  !! displacement gradients, `grad(1:nsd, 1:nsd, 1:ncol)`
  INTEGER(I4B), INTENT(IN) :: nsd
  !! number of spatial dimensions
  INTEGER(I4B), INTENT(IN) :: ncol
  !! number of points
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! `ans(1:6, ip)` is the strain at point `ip`

  INTEGER(I4B) :: ip

  ip_loop: DO ip = 1, ncol
    CALL VoigtStrainFromGradient(grad=grad(:, :, ip), nsd=nsd, &
                                 ans=ans(1:6, ip))
  END DO ip_loop
END SUBROUTINE SmallStrain

!----------------------------------------------------------------------------
!                                                              CheckGradient
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
!> Debug checks of SetElementFromGradient

SUBROUTINE CheckGradient(obj, grad, nsd, ncol)
  CLASS(TensorMeshField_), INTENT(IN) :: obj
  !! tensor field
  REAL(DFP), INTENT(IN) :: grad(:, :, :)
  !! displacement gradients
  INTEGER(I4B), INTENT(IN) :: nsd
  !! number of spatial dimensions
  INTEGER(I4B), INTENT(IN) :: ncol
  !! number of quadrature points of the element

  CHARACTER(*), PARAMETER :: myName = "CheckGradient()"
  LOGICAL(LGT) :: isok

  isok = obj%ncomp .GT. 0
  CALL AssertError1(isok, myName, "The field has no tensor type.")

  isok = obj%tensorType .EQ. GeneralTensor .OR. &
         obj%voigtType .EQ. StrainTypeVoigt
  CALL AssertError1(isok, myName, "The field should be a GeneralTensor "// &
                    "or a SymTensor with StrainTypeVoigt.")

  isok = obj%voigtForm .NE. VoigtFormAxisymmetric
  CALL AssertError1(isok, myName, "The axisymmetric form needs the "// &
                    "hoop entry u_r / r. Use SetElementTensor.")

  isok = obj%tensorType .NE. GeneralTensor .OR. &
         ALL(obj%isActive([1, 5, 9]))
  CALL AssertError1(isok, myName, "A GeneralTensor needs active "// &
                    "diagonal entries. Use VoigtForm3D or a Full form.")

  isok = nsd .GE. 1 .AND. nsd .LE. 3
  CALL AssertError1(isok, myName, "nsd should be 1, 2 or 3.")

  isok = SIZE(grad, 1) .GE. nsd .AND. SIZE(grad, 2) .GE. nsd
  CALL AssertError1(isok, myName, &
                    "SIZE(grad, 1) and SIZE(grad, 2) should be >= nsd.")

  CALL AssertError3(ncol, SIZE(grad, 3), myName, &
                    "a=number of quadrature points, b=SIZE(grad, 3)")
END SUBROUTINE CheckGradient
#endif

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
