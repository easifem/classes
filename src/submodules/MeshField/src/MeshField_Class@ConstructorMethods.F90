! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(MeshField_Class) ConstructorMethods
USE Display_Method, ONLY: ToString
USE FieldOpt_Class, ONLY: TypeFieldOpt
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "MeshField_Class@ConstructorMethods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                     ScalarMeshFieldInitiate
!----------------------------------------------------------------------------

MODULE PROCEDURE ScalarMeshFieldInitiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ScalarMeshFieldInitiate()"
#endif

INTEGER(I4B) :: s(1)
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (varType .EQ. TypeFieldOpt%constant) .OR. &
       (varType .EQ. TypeFieldOpt%space)
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    '[ARG ERROR] :: varType must be constant or space; use '// &
    'STScalarMeshFieldInitiate for time or spaceTime')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

isok = varType .EQ. TypeFieldOpt%constant
IF (isok) THEN
  s = 1
ELSE
  s = nns
END IF

CALL obj%Initiate( &
  name=name, fieldType=fieldType, varType=varType, engine=engine, &
  defineOn=defineOn, rank=TypeFieldOpt%scalar, s=s, mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE ScalarMeshFieldInitiate

!----------------------------------------------------------------------------
!                                                  STScalarMeshFieldInitiate
!----------------------------------------------------------------------------

MODULE PROCEDURE STScalarMeshFieldInitiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STScalarMeshFieldInitiate()"
#endif

INTEGER(I4B) :: s(2), n
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

isok = varType .EQ. TypeFieldOpt%constant
IF (isok) THEN
  s = 1
  n = 1
ELSE
  s(1) = nns
  s(2) = nnt
  n = 2
END IF

isok = varType .EQ. TypeFieldOpt%time
IF (isok) THEN
  CALL obj%Initiate( &
    name=name, fieldType=fieldType, varType=varType, engine=engine, &
    defineOn=defineOn, rank=TypeFieldOpt%scalar, s=s(n:n), mesh=mesh)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL obj%Initiate( &
  name=name, fieldType=fieldType, varType=varType, engine=engine, &
  defineOn=defineOn, rank=TypeFieldOpt%scalar, s=s(1:n), mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STScalarMeshFieldInitiate

!----------------------------------------------------------------------------
!                                                    VectorMeshFieldInitiate
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorMeshFieldInitiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorMeshFieldInitiate()"
#endif

INTEGER(I4B) :: s(2), n
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (varType .EQ. TypeFieldOpt%constant) .OR. &
       (varType .EQ. TypeFieldOpt%space)
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    '[ARG ERROR] :: varType must be constant or space; use '// &
    'STVectorMeshFieldInitiate for time or spaceTime')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

isok = varType .EQ. TypeFieldOpt%constant
IF (isok) THEN
  s = spaceCompo
  n = 1
ELSE
  s(1) = spaceCompo
  s(2) = nns
  n = 2
END IF

CALL obj%Initiate( &
  name=name, fieldType=fieldType, varType=varType, engine=engine, &
  defineOn=defineOn, rank=TypeFieldOpt%vector, s=s(1:n), mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VectorMeshFieldInitiate

!----------------------------------------------------------------------------
!                                                   STVectorMeshFieldInitiate
!----------------------------------------------------------------------------

MODULE PROCEDURE STVectorMeshFieldInitiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STVectorMeshFieldInitiate()"
#endif
INTEGER(I4B) :: s(3), n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (varType)
CASE (TypeFieldOpt%constant)
  s = spaceCompo
  n = 1
CASE (TypeFieldOpt%time)
  s(1) = spaceCompo
  s(2) = nnt
  n = 2
CASE DEFAULT
  s(1) = spaceCompo
  s(2) = nns
  s(3) = nnt
  n = 3
END SELECT

CALL obj%Initiate( &
  name=name, fieldType=fieldType, varType=varType, engine=engine, &
  defineOn=defineOn, rank=TypeFieldOpt%vector, s=s(1:n), mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STVectorMeshFieldInitiate

!----------------------------------------------------------------------------
!                                                     TensorMeshFieldInitiate
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorMeshFieldInitiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "TensorMeshFieldInitiate()"
#endif

INTEGER(I4B) :: s(3), n
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (varType .EQ. TypeFieldOpt%constant) .OR. &
       (varType .EQ. TypeFieldOpt%space)
IF (.NOT. isok) THEN
  CALL e%RaiseError(modName//'::'//myName//' - '// &
    '[ARG ERROR] :: varType must be constant or space; use '// &
    'STTensorMeshFieldInitiate for time or spaceTime')
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

isok = varType .EQ. TypeFieldOpt%constant
IF (isok) THEN
  n = 2
  s(1) = dim1
  s(2) = dim2
ELSE
  n = 3
  s(1) = dim1
  s(2) = dim2
  s(3) = nns
END IF

CALL obj%Initiate( &
  name=name, fieldType=fieldType, varType=varType, engine=engine, &
  defineOn=defineOn, rank=TypeFieldOpt%matrix, s=s(1:n), mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TensorMeshFieldInitiate

!----------------------------------------------------------------------------
!                                                   STTensorMeshFieldInitiate
!----------------------------------------------------------------------------

MODULE PROCEDURE STTensorMeshFieldInitiate
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STTensorMeshFieldInitiate()"
#endif

INTEGER(I4B) :: s(4), n

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (varType)
CASE (TypeFieldOpt%constant)
  n = 2
  s(1) = dim1
  s(2) = dim2
CASE (TypeFieldOpt%time)
  n = 3
  s(1) = dim1
  s(2) = dim2
  s(3) = nnt
CASE DEFAULT
  n = 4
  s(1) = dim1
  s(2) = dim2
  s(3) = nns
  s(4) = nnt
END SELECT

CALL obj%Initiate( &
  name=name, fieldType=fieldType, varType=varType, engine=engine, &
  defineOn=defineOn, rank=TypeFieldOpt%matrix, s=s(1:n), mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STTensorMeshFieldInitiate

!----------------------------------------------------------------------------
!                                                   ScalarMeshFieldInitiate4
!----------------------------------------------------------------------------

MODULE PROCEDURE ScalarMeshFieldInitiate4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "ScalarMeshFieldInitiate4()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: returnType, argType, nns, varType, fieldType

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nns = mesh%GetMaxNNE()
returnType = func%GetReturnType()

#ifdef DEBUG_VER
isok = returnType .EQ. TypeFieldOpt%scalar
CALL AssertError1(isok, myName, "returnType should be scalar.")
#endif

fieldType = TypeFieldOpt%normal
argType = func%GetArgType()
varType = argType

IF (argType .EQ. TypeFieldOpt%constant) THEN
  fieldType = TypeFieldOpt%constant
  varType = fieldType
END IF

CALL ScalarMeshFieldInitiate( &
  obj=obj, name=name, fieldType=fieldType, varType=varType, engine=engine, &
  defineOn=TypeFieldOpt%nodal, nns=nns, mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE ScalarMeshFieldInitiate4

!----------------------------------------------------------------------------
!                                                  STScalarMeshFieldInitiate4
!----------------------------------------------------------------------------

MODULE PROCEDURE STScalarMeshFieldInitiate4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STScalarMeshFieldInitiate4()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: returnType, argType, nns, varType, fieldType

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nns = mesh%GetMaxNNE()
returnType = func%GetReturnType()

#ifdef DEBUG_VER
isok = returnType .EQ. TypeFieldOpt%scalar
CALL AssertError1(isok, myName, 'returnType should be Scalar.')
#endif

fieldType = TypeFieldOpt%normal
argType = func%GetArgType()
varType = argType

IF (argType .EQ. TypeFieldOpt%constant) THEN
  fieldType = TypeFieldOpt%constant
  varType = fieldType
END IF

CALL STScalarMeshFieldInitiate( &
  obj=obj, name=name, fieldType=fieldType, &
  varType=varType, engine=engine, &
  defineOn=TypeFieldOpt%nodal, nns=nns, &
  nnt=nnt, mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE STScalarMeshFieldInitiate4

!----------------------------------------------------------------------------
!                                                   VectorMeshFieldInitiate4
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorMeshFieldInitiate4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorMeshFieldInitiate4()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: returnType, argType, nns, varType, fieldType, numReturns

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nns = mesh%GetMaxNNE()

returnType = func%GetReturnType()

#ifdef DEBUG_VER
isok = returnType .EQ. TypeFieldOpt%vector
CALL AssertError1(isok, myName, &
                  'For VectorMeshField returnType should be Vector.')
#endif

argType = func%GetArgType()
numReturns = func%GetNumReturns()
fieldType = TypeFieldOpt%normal
varType = argType

IF (argType .EQ. TypeFieldOpt%constant) THEN
  fieldType = TypeFieldOpt%constant
  varType = fieldType
END IF

CALL VectorMeshFieldInitiate( &
  obj=obj, name=name, fieldType=fieldType, &
  varType=varType, engine=engine, &
  defineOn=TypeFieldOpt%nodal, &
  spaceCompo=numReturns, nns=nns, mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VectorMeshFieldInitiate4

!----------------------------------------------------------------------------
!                                                  STVectorMeshFieldInitiate4
!----------------------------------------------------------------------------

MODULE PROCEDURE STVectorMeshFieldInitiate4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STVectorMeshFieldInitiate4()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: returnType, argType, nns, varType, fieldType, numReturns

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nns = mesh%GetMaxNNE()
returnType = func%GetReturnType()

#ifdef DEBUG_VER
isok = returnType .EQ. TypeFieldOpt%vector
CALL AssertError1(isok, myName, 'returnType should be Vector.')
#endif

argType = func%GetArgType()
numReturns = func%GetNumReturns()
fieldType = TypeFieldOpt%normal
varType = argType

IF (argType .EQ. TypeFieldOpt%constant) THEN
  fieldType = TypeFieldOpt%constant
  varType = fieldType
END IF

CALL STVectorMeshFieldInitiate( &
  obj=obj, name=name, fieldType=fieldType, &
  varType=varType, engine=engine, &
  defineOn=TypeFieldOpt%nodal, &
  spaceCompo=numReturns, nns=nns, nnt=nnt, &
  mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STVectorMeshFieldInitiate4

!----------------------------------------------------------------------------
!                                                   TensorMeshFieldInitiate4
!----------------------------------------------------------------------------

MODULE PROCEDURE TensorMeshFieldInitiate4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "TensorMeshFieldInitiate4()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: returnType, argType, nns, varType, fieldType, dims(2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nns = mesh%GetMaxNNE()

returnType = func%GetReturnType()

#ifdef DEBUG_VER
isok = returnType .EQ. TypeFieldOpt%matrix
CALL AssertError1(isok, myName, 'Return type should be Matrix.')
#endif

argType = func%GetArgType()
dims = func%GetReturnShape()
fieldType = TypeFieldOpt%normal
varType = argType

IF (argType .EQ. TypeFieldOpt%constant) THEN
  fieldType = argType
  varType = argType
END IF

CALL TensorMeshFieldInitiate( &
  obj=obj, name=name, fieldType=fieldType, &
  varType=varType, engine=engine, &
  defineOn=TypeFieldOpt%nodal, dim1=dims(1), &
  dim2=dims(2), nns=nns, mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE TensorMeshFieldInitiate4

!----------------------------------------------------------------------------
!                                                  STTensorMeshFieldInitiate4
!----------------------------------------------------------------------------

MODULE PROCEDURE STTensorMeshFieldInitiate4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "STTensorMeshFieldInitiate4()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: returnType, argType, nns, varType, fieldType, dims(2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nns = mesh%GetMaxNNE()

returnType = func%GetReturnType()

#ifdef DEBUG_VER
isok = returnType .EQ. TypeFieldOpt%matrix
CALL AssertError1(isok, myName, 'returnType should be Matrix')
#endif

argType = func%GetArgType()
dims = func%GetReturnShape()
fieldType = TypeFieldOpt%normal
varType = argType
IF (argType .EQ. TypeFieldOpt%constant) THEN
  fieldType = argType
  varType = argType
END IF

CALL STTensorMeshFieldInitiate( &
  obj=obj, name=name, fieldType=fieldType, &
  varType=varType, engine=engine, &
  defineOn=TypeFieldOpt%nodal, dim1=dims(1), &
  dim2=dims(2), nns=nns, nnt=nnt, mesh=mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE STTensorMeshFieldInitiate4

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Vector()"
#endif
#include "../../include/deallocate_vector.F90"
END PROCEDURE obj_Deallocate_Vector

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Ptr_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Ptr_Vector()"
#endif
#include "../../include/deallocate_vector_ptr.F90"
END PROCEDURE obj_Deallocate_Ptr_Vector

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
