!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a boundary condition and read back its parameters
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The boundary is line 1 of square_3x2.h5 (the bottom edge).
!
! The tests check that:
!
! - a new object is not initiated,
! - Initiate without options gives the defaults of TypeBCOpt,
! - Initiate keeps the options that are given,
! - GetParam, GetDOFNo, IsUseFunction and IsInitiated agree.

PROGRAM main
USE AbstractBC_Class, ONLY: TypeBCOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(DirichletBC_) :: obj

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "new object: IsInitiated is false")
END BLOCK

! Test 2: defaults when no option is given
BLOCK
  LOGICAL(LGT) :: isInitiated, isNormal, isTangent, isUseExternal, &
                  isUserFunction, useFunction, isSelectionByMeshID
  INTEGER(I4B) :: idof, nodalValueType

  CALL obj%Initiate(boundary=boundary, dom=dom)

  CALL obj%GetParam( &
    isInitiated=isInitiated, isNormal=isNormal, isTangent=isTangent, &
    isUseExternal=isUseExternal, isUserFunction=isUserFunction, &
    useFunction=useFunction, idof=idof, nodalValueType=nodalValueType, &
    isSelectionByMeshID=isSelectionByMeshID)

  CALL OK(obj%IsInitiated() .AND. isInitiated, "defaults: IsInitiated")
  CALL OK(idof .EQ. TypeBCOpt%idof, "defaults: idof")
  CALL OK(obj%GetDOFNo() .EQ. TypeBCOpt%idof, "defaults: GetDOFNo")
  CALL OK(nodalValueType .EQ. fevaropt%constant, &
          "defaults: nodalValueType is constant")
  CALL OK(.NOT. ANY([isNormal, isTangent, isUseExternal]), &
          "defaults: isNormal, isTangent, isUseExternal are false")
  CALL OK(.NOT. ANY([isUserFunction, useFunction, obj%IsUseFunction()]), &
          "defaults: no user function")
  CALL OK(isSelectionByMeshID, "defaults: boundary is by mesh id")
END BLOCK

! Test 3: the given options are kept
BLOCK
  LOGICAL(LGT) :: isUseExternal, isUserFunction
  INTEGER(I4B) :: idof, nodalValueType

  CALL obj%Initiate(boundary=boundary, dom=dom, name="u", idof=2_I4B, &
                    nodalValueType=fevaropt%space, isUseExternal=math%yes, &
                    isUserFunction=math%yes)

  CALL obj%GetParam(idof=idof, nodalValueType=nodalValueType, &
                    isUseExternal=isUseExternal, &
                    isUserFunction=isUserFunction)

  CALL OK(idof .EQ. 2 .AND. obj%GetDOFNo() .EQ. 2, "options: idof")
  CALL OK(nodalValueType .EQ. fevaropt%space, "options: nodalValueType")
  CALL OK(isUseExternal, "options: isUseExternal")
  CALL OK(isUserFunction .AND. obj%IsUseFunction(), &
          "options: isUserFunction")
END BLOCK

CALL obj%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
