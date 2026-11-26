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
! date: 2026-11-25
! summary: Get methods of AbstractAdditiveElastoPlasticModel_

SUBMODULE(AbstractAdditiveElastoPlasticModel_Class) GetMethods
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  AbstractInfinitesimalStrainModelValidateProps
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
  "AbstractAdditiveElastoPlasticModel_Class@GetMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            UsesElasticModel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_UsesElasticModel
ans = math%yes
END PROCEDURE obj_UsesElasticModel

!----------------------------------------------------------------------------
!                                                         GetElasticPropsSize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetElasticPropsSize
ans = math%zero_i
IF (ALLOCATED(obj%elastic)) ans = obj%elastic%GetTotalProps()
END PROCEDURE obj_GetElasticPropsSize

!----------------------------------------------------------------------------
!                                                     IsElasticModelSupported
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsElasticModelSupported
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_IsElasticModelSupported()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = elastic%GetElasticityType() .EQ. TypeElasticityOpt%isotropic
IF (ans) ans = elastic%IsElasticityConstant()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_IsElasticModelSupported

!----------------------------------------------------------------------------
!                                                               GetTotalProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalProps
ans = obj%GetElasticPropsSize() + obj%GetTotalOwnProps()
END PROCEDURE obj_GetTotalProps

!----------------------------------------------------------------------------
!                                                                 GetPropName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetPropName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetPropName()"
#endif

INTEGER(I4B) :: ne

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ne = obj%GetElasticPropsSize()
IF (indx .GE. 1 .AND. indx .LE. ne) THEN
  ans = obj%elastic%GetPropName(indx)
ELSE IF (indx .GT. ne) THEN
  ans = obj%GetOwnPropName(indx - ne)
ELSE
  ans = ""
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetPropName

!----------------------------------------------------------------------------
!                                                              GetTotalInputs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalInputs
ans = ElasticInputSize(obj) + obj%GetTotalOwnInputs()
END PROCEDURE obj_GetTotalInputs

!----------------------------------------------------------------------------
!                                                                GetInputSize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInputSize
INTEGER(I4B) :: nie

nie = ElasticInputSize(obj)
IF (indx .GE. 1 .AND. indx .LE. nie) THEN
  ans = obj%elastic%GetInputSize(indx)
ELSE IF (indx .GT. nie) THEN
  ans = obj%GetOwnInputSize(indx - nie)
ELSE
  ans = math%zero_i
END IF
END PROCEDURE obj_GetInputSize

!----------------------------------------------------------------------------
!                                                                GetInputName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInputName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetInputName()"
#endif

INTEGER(I4B) :: nie

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nie = ElasticInputSize(obj)
IF (indx .GE. 1 .AND. indx .LE. nie) THEN
  ans = obj%elastic%GetInputName(indx)
ELSE IF (indx .GT. nie) THEN
  ans = obj%GetOwnInputName(indx - nie)
ELSE
  ans = ""
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetInputName

!----------------------------------------------------------------------------
!                                                             IsInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInputRequired
INTEGER(I4B) :: nie

nie = ElasticInputSize(obj)
IF (indx .GE. 1 .AND. indx .LE. nie) THEN
  ans = obj%elastic%IsInputRequired(indx)
ELSE IF (indx .GT. nie) THEN
  ans = obj%IsOwnInputRequired(indx - nie)
ELSE
  ans = math%no
END IF
END PROCEDURE obj_IsInputRequired

!----------------------------------------------------------------------------
!                                                                 IsInputUsed
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsInputUsed
INTEGER(I4B) :: nie

nie = ElasticInputSize(obj)
ans = math%no
IF (indx .LT. 1 .OR. indx .GT. SIZE(isGiven)) RETURN
IF (indx .LE. nie) THEN
  ans = obj%elastic%IsInputUsed(indx, isGiven(1:nie))
ELSE
  ans = isGiven(indx)
END IF
END PROCEDURE obj_IsInputUsed

!----------------------------------------------------------------------------
!                                                              PropsFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PropsFromInput
INTEGER(I4B) :: ne, nie, nve, np, nip, nvo
LOGICAL(LGT) :: isokOwn
CHARACTER(:), ALLOCATABLE :: msgE, msgOwn

! inputs (isGiven) and their values (vals) of the elastic model, then of
! the model itself
ne = obj%GetElasticPropsSize()
nie = ElasticInputSize(obj)
nve = ElasticInputValues(obj)
np = obj%GetTotalOwnProps()
nip = obj%GetTotalOwnInputs()
nvo = OwnInputValues(obj)

isok = math%yes
msgE = ""
IF (ALLOCATED(obj%elastic)) THEN
  CALL obj%elastic%PropsFromInput(vals=vals(1:nve), isGiven=isGiven(1:nie), &
                                  props=props(1:ne), isok=isok, msg=msgE)
END IF

CALL obj%OwnPropsFromInput(vals=vals(nve + 1:nve + nvo), &
                           isGiven=isGiven(nie + 1:nie + nip), &
                           props=props(ne + 1:ne + np), isok=isokOwn, &
                           msg=msgOwn)

IF (PRESENT(msg)) THEN
  msg = ""
  IF (.NOT. isokOwn) msg = msgOwn
  IF (.NOT. isok) msg = msgE
END IF
isok = isok .AND. isokOwn
END PROCEDURE obj_PropsFromInput

!----------------------------------------------------------------------------
!                                                               ValidateProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateProps
INTEGER(I4B) :: ne, np

ne = obj%GetElasticPropsSize()
np = obj%GetTotalOwnProps()

IF (ALLOCATED(obj%elastic)) THEN
  CALL obj%elastic%ValidateProps(props=props(1:ne), isok=isok, msg=msg)
ELSE
  CALL AbstractInfinitesimalStrainModelValidateProps(obj=obj, props=props, &
                                                     isok=isok, msg=msg)
END IF
IF (.NOT. isok) RETURN

CALL obj%ValidateOwnProps(props=props(ne + 1:ne + np), isok=isok, msg=msg)
END PROCEDURE obj_ValidateProps

!----------------------------------------------------------------------------
!                                                               ValidateModel
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateModel
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ValidateModel()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = math%yes
IF (PRESENT(msg)) msg = ""

IF (obj%UsesElasticModel()) THEN
  CALL ValidateElasticModel(obj=obj, isok=isok, msg=msg)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ValidateModel

!----------------------------------------------------------------------------
!                                                                   IsPlastic
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsPlastic
ans = math%yes
END PROCEDURE obj_IsPlastic

!----------------------------------------------------------------------------
!                                                           GetTotalOwnInputs
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetTotalOwnInputs
ans = obj%GetTotalOwnProps()
END PROCEDURE obj_GetTotalOwnInputs

!----------------------------------------------------------------------------
!                                                             GetOwnInputSize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetOwnInputSize
ans = math%zero_i
IF (indx .GE. 1 .AND. indx .LE. obj%GetTotalOwnInputs()) ans = math%one_i
END PROCEDURE obj_GetOwnInputSize

!----------------------------------------------------------------------------
!                                                             GetOwnInputName
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetOwnInputName
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetOwnInputName()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

ans = obj%GetOwnPropName(indx)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_GetOwnInputName

!----------------------------------------------------------------------------
!                                                          IsOwnInputRequired
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsOwnInputRequired
ans = math%no
END PROCEDURE obj_IsOwnInputRequired

!----------------------------------------------------------------------------
!                                                           OwnPropsFromInput
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_OwnPropsFromInput
INTEGER(I4B) :: ii, jj, np, iv

np = obj%GetTotalOwnProps()
props(1:np) = math%zero

! the values of the own inputs in order; zeros for an input not given
iv = 0
ii_loop: DO ii = 1, obj%GetTotalOwnInputs()
  DO jj = 1, obj%GetOwnInputSize(ii)
    iv = iv + 1
    IF (iv .GT. np) EXIT ii_loop
    IF (isGiven(ii)) props(iv) = vals(iv)
  END DO
END DO ii_loop

isok = math%yes
IF (PRESENT(msg)) msg = ""
END PROCEDURE obj_OwnPropsFromInput

!----------------------------------------------------------------------------
!                                                            ValidateOwnProps
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ValidateOwnProps
isok = math%yes
IF (PRESENT(msg)) msg = ""
END PROCEDURE obj_ValidateOwnProps

!----------------------------------------------------------------------------
!                                                            ElasticInputSize
!----------------------------------------------------------------------------

!> Number of inputs of the elastic model, zero without one

PURE FUNCTION ElasticInputSize(obj) RESULT(ans)
  CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans

  ans = 0
  IF (ALLOCATED(obj%elastic)) ans = obj%elastic%GetTotalInputs()
END FUNCTION ElasticInputSize

!----------------------------------------------------------------------------
!                                                          ElasticInputValues
!----------------------------------------------------------------------------

!> Number of values of the inputs of the elastic model, zero without one

PURE FUNCTION ElasticInputValues(obj) RESULT(ans)
  CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans

  ans = 0
  IF (ALLOCATED(obj%elastic)) ans = obj%elastic%GetTotalInputValues()
END FUNCTION ElasticInputValues

!----------------------------------------------------------------------------
!                                                              OwnInputValues
!----------------------------------------------------------------------------

!> Number of values of the inputs of the model itself

PURE FUNCTION OwnInputValues(obj) RESULT(ans)
  CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans

  INTEGER(I4B) :: ii

  ans = 0
  DO ii = 1, obj%GetTotalOwnInputs()
    ans = ans + obj%GetOwnInputSize(ii)
  END DO
END FUNCTION OwnInputValues

!----------------------------------------------------------------------------
!                                                        ValidateElasticModel
!----------------------------------------------------------------------------

!> Check the elastic model: it is set, its own `ValidateModel` passes, and
! the model supports it

SUBROUTINE ValidateElasticModel(obj, isok, msg)
  CLASS(AbstractAdditiveElastoPlasticModel_), INTENT(IN) :: obj
  LOGICAL(LGT), INTENT(OUT) :: isok
  CHARACTER(:), ALLOCATABLE, OPTIONAL, INTENT(OUT) :: msg

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ValidateElasticModel()"
#endif

  CHARACTER(:), ALLOCATABLE :: reason

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  reason = ""
  isok = ALLOCATED(obj%elastic)

  IF (.NOT. isok) THEN
    reason = "the elastic model is not set"
  ELSE
    CALL obj%elastic%ValidateModel(isok=isok, msg=reason)
    IF (isok) THEN
      isok = obj%IsElasticModelSupported(obj%elastic)
      IF (.NOT. isok) THEN
        reason = "the elastic model is not supported by "//obj%GetName()
      END IF
    END IF
  END IF

  IF (PRESENT(msg)) msg = reason

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ValidateElasticModel

END SUBMODULE GetMethods
