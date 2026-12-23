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
! summary: Implementation of the get methods of TensorMeshField_
!
! `GetElementInvariant_` computes the invariants point by point with
! `VoigtUtility` and `DET` of `InvUtility`.

SUBMODULE(TensorMeshField_Class) GetMethods
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: GeneralTensor
USE GlobalData, ONLY: StrainTypeVoigt
USE InvUtility, ONLY: DET
USE VoigtUtility, ONLY: VoigtDev
USE VoigtUtility, ONLY: VoigtStressNorm
USE VoigtUtility, ONLY: VoigtTrace

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "TensorMeshField_Class@GetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                              GetTensorType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTensorType
ans = obj%tensorType
END PROCEDURE obj_GetTensorType

!----------------------------------------------------------------------------
!                                                               GetVoigtForm
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetVoigtForm
ans = obj%voigtForm
END PROCEDURE obj_GetVoigtForm

!----------------------------------------------------------------------------
!                                                               GetVoigtType
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetVoigtType
ans = obj%voigtType
END PROCEDURE obj_GetVoigtType

!----------------------------------------------------------------------------
!                                                         GetTotalComponents
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalComponents
ans = obj%ncomp
END PROCEDURE obj_GetTotalComponents

!----------------------------------------------------------------------------
!                                                       GetActiveComponents_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetActiveComponents_
INTEGER(I4B) :: ii

tsize = 0
row_loop: DO ii = 1, obj%ncomp
  IF (.NOT. obj%isActive(ii)) CYCLE row_loop
  tsize = tsize + 1
  ans(tsize) = ii
END DO row_loop
END PROCEDURE obj_GetActiveComponents_

!----------------------------------------------------------------------------
!                                                       GetElementInvariant_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElementInvariant_
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetElementInvariant_()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: s(fevaropt%maxRank), ssize, npts
LOGICAL(LGT) :: isLocalNumber

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = obj%ncomp .GT. 0
CALL AssertError1(isok, myName, "The field has no tensor type.")

isok = invariant .GE. TypeTensorMeshFieldOpt%trace .AND. &
       invariant .LE. TypeTensorMeshFieldOpt%det
CALL AssertError1(isok, myName, &
                  "invariant is not a TypeTensorMeshFieldOpt constant.")

isok = invariant .NE. TypeTensorMeshFieldOpt%equivalent .OR. &
       obj%tensorType .EQ. SymTensor
CALL AssertError1(isok, myName, "equivalent needs a SymTensor field.")
#endif

isLocalNumber = math%no
IF (PRESENT(islocal)) isLocalNumber = islocal

CALL obj%GetShape(globalElement=globalElement, islocal=isLocalNumber, &
                  ans=s, tsize=ssize)
npts = s(2)
tsize = npts

#ifdef DEBUG_VER
CALL AssertError3(npts, SIZE(ans), myName, &
                  "a=number of quadrature points, b=SIZE(ans)")
#endif

BLOCK
  REAL(DFP) :: val(obj%ncomp, MAX(npts, 1))
  INTEGER(I4B) :: nrow, ncol, ip

  CALL obj%GetElementValue_(globalElement=globalElement, &
                            islocal=isLocalNumber, ans=val, nrow=nrow, &
                            ncol=ncol)

  ip_loop: DO ip = 1, ncol
    IF (obj%tensorType .EQ. GeneralTensor) THEN
      ans(ip) = GeneralInvariant(v=val(1:9, ip), invariant=invariant)
    ELSE
      ans(ip) = SymInvariant(v=val(1:6, ip), voigtType=obj%voigtType, &
                             invariant=invariant)
    END IF
  END DO ip_loop
END BLOCK

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetElementInvariant_

!----------------------------------------------------------------------------
!                                                               SymInvariant
!----------------------------------------------------------------------------

!> Invariant of a symmetric tensor in 3D Voigt form

PURE FUNCTION SymInvariant(v, voigtType, invariant) RESULT(ans)
  REAL(DFP), INTENT(IN) :: v(6)
  !! tensor, `[11, 22, 33, 12, 23, 13]`
  INTEGER(I4B), INTENT(IN) :: voigtType
  !! `StrainTypeVoigt` if the shear entries are engineering shears
  INTEGER(I4B), INTENT(IN) :: invariant
  !! one of `TypeTensorMeshFieldOpt`
  REAL(DFP) :: ans
  !! invariant

  REAL(DFP) :: t(6), m(3, 3)
  LOGICAL(LGT) :: isStrain

  isStrain = voigtType .EQ. StrainTypeVoigt

  ! tensor shear entries
  t = v
  IF (isStrain) t(4:6) = math%half * v(4:6)

  SELECT CASE (invariant)
  CASE (TypeTensorMeshFieldOpt%trace)
    ans = VoigtTrace(t)

  CASE (TypeTensorMeshFieldOpt%mean)
    ans = math%one_by_three * VoigtTrace(t)

  CASE (TypeTensorMeshFieldOpt%norm)
    ans = VoigtStressNorm(t)

  CASE (TypeTensorMeshFieldOpt%equivalent)
    ans = MERGE(math%sqrt_two_by_three, math%sqrt_three_by_two, isStrain) &
          * VoigtStressNorm(VoigtDev(t))

  CASE (TypeTensorMeshFieldOpt%det)
    CALL MatrixFromVoigt(v=t, ans=m)
    ans = DET(m)

  CASE DEFAULT
    ans = math%zero
  END SELECT
END FUNCTION SymInvariant

!----------------------------------------------------------------------------
!                                                           GeneralInvariant
!----------------------------------------------------------------------------

!> Invariant of a tensor in column-major order

PURE FUNCTION GeneralInvariant(v, invariant) RESULT(ans)
  REAL(DFP), INTENT(IN) :: v(9)
  !! tensor, `[11, 21, 31, 12, 22, 32, 13, 23, 33]`
  INTEGER(I4B), INTENT(IN) :: invariant
  !! one of `TypeTensorMeshFieldOpt`, except `equivalent`
  REAL(DFP) :: ans
  !! invariant, 0 for `equivalent`

  SELECT CASE (invariant)
  CASE (TypeTensorMeshFieldOpt%trace)
    ans = v(1) + v(5) + v(9)

  CASE (TypeTensorMeshFieldOpt%mean)
    ans = math%one_by_three * (v(1) + v(5) + v(9))

  CASE (TypeTensorMeshFieldOpt%norm)
    ans = SQRT(SUM(v**2))

  CASE (TypeTensorMeshFieldOpt%det)
    ans = DET(RESHAPE(v, [3, 3]))

  CASE DEFAULT
    ans = math%zero
  END SELECT
END FUNCTION GeneralInvariant

!----------------------------------------------------------------------------
!                                                            MatrixFromVoigt
!----------------------------------------------------------------------------

!> 3 x 3 matrix of a symmetric tensor in 3D Voigt form, tensor shears

PURE SUBROUTINE MatrixFromVoigt(v, ans)
  REAL(DFP), INTENT(IN) :: v(6)
  !! tensor, `[11, 22, 33, 12, 23, 13]`, tensor shear entries
  REAL(DFP), INTENT(OUT) :: ans(3, 3)
  !! symmetric matrix

  ans(1, 1) = v(1)
  ans(2, 2) = v(2)
  ans(3, 3) = v(3)
  ans(1, 2) = v(4)
  ans(2, 1) = v(4)
  ans(2, 3) = v(5)
  ans(3, 2) = v(5)
  ans(1, 3) = v(6)
  ans(3, 1) = v(6)
END SUBROUTINE MatrixFromVoigt

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE GetMethods
