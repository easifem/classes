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

!> author: Shion Shimizu
! date: 2026-12-17
! summary: Implementation of constructor methods of RayleighDamping_
!
! `ImportFromToml` reads the specs, `Initiate` builds the field.
! `EvalSpec` evaluates a spec at points for both forms.

SUBMODULE(RayleighDamping_Class) ConstructorMethods
USE Display_Method, ONLY: ToString
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE MeshField_Class, ONLY: InitiateQuadraturePoints
USE ReallocateUtility, ONLY: Reallocate
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_key
USE TomlUtility, ONLY: GetValue

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "RayleighDamping_Class@ConstructorMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml()"
#endif

TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: ii, ispec, nmat, origin, STAT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()

! without names, one slot stands for all solids (default spec only)
obj%isNamed = PRESENT(materialNames)
IF (obj%isNamed) THEN
  nmat = SIZE(materialNames)
  ALLOCATE (obj%matName(nmat))
  DO ii = 1, nmat
    obj%matName(ii) = materialNames(ii)%chars()
  END DO
ELSE
  nmat = 1
  ALLOCATE (obj%matName(1))
  obj%matName(1) = "all solids"
END IF

CALL Reallocate(obj%matSpec, nmat)

node => NULL()
CALL toml_get(table, "rayleighDamping", node, origin=origin, &
              requested=math%no, STAT=STAT)

IF (.NOT. ASSOCIATED(node)) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

CALL ImportSpecs(obj=obj, node=node)
CALL ImportFrequency(obj=obj, node=node)

! alpha is nonzero if given, or from dampingRatio with f1 > 0
obj%isDamped = ANY(obj%matSpec .GT. 0)
obj%isAlpha = math%no

mat_loop: DO ii = 1, nmat
  ispec = obj%matSpec(ii)
  IF (ispec .EQ. 0) CYCLE mat_loop
  obj%isAlpha = obj%isAlpha .OR. obj%spec(ispec)%isAlpha .OR. &
                (obj%spec(ispec)%isRatio .AND. obj%omega(1) .GT. math%zero)
END DO mat_loop

NULLIFY (node)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml

!----------------------------------------------------------------------------
!                                                               ImportSpecs
!----------------------------------------------------------------------------

!> spec(1) (the default) from the keys directly under the table, one
! spec per solid subtable; the spec used by every solid

SUBROUTINE ImportSpecs(obj, node)
  CLASS(RayleighDamping_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportSpecs()"
#endif
  TYPE(toml_key), ALLOCATABLE :: keys(:)
  TYPE(toml_table), POINTER :: sub
  INTEGER(I4B) :: ii, imat, nspec, origin, STAT

  CALL node%get_keys(keys)
#ifdef DEBUG_VER
  CALL CheckKeys(obj=obj, keys=keys)
#endif

  nspec = CountSolidSpecs(obj, keys) + 1

  ALLOCATE (obj%spec(nspec))
  obj%spec(1)%name = "default"
  CALL ImportSpec(sp=obj%spec(1), node=node)

  nspec = 1

  solid_loop: DO ii = 1, SIZE(keys)
    IF (.NOT. IsSolidKey(keys(ii)%key)) CYCLE solid_loop
    imat = SolidIndex(obj, keys(ii)%key)
    IF (imat .EQ. 0) CYCLE solid_loop
    nspec = nspec + 1
    obj%spec(nspec)%name = keys(ii)%key
    sub => NULL()
    CALL toml_get(node, keys(ii)%key, sub, origin=origin, &
                  requested=math%no, STAT=STAT)
#ifdef DEBUG_VER
    IF (.NOT. ASSOCIATED(sub)) THEN
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        '[CONFIG ERROR] :: [rayleighDamping.'// &
                        keys(ii)%key//'] should be a table.')
      RETURN
    END IF
#endif

#ifdef DEBUG_VER
    CALL CheckSpecKeys(name=keys(ii)%key, node=sub)
#endif
    CALL ImportSpec(sp=obj%spec(nspec), node=sub)
    obj%matSpec(imat) = nspec
  END DO solid_loop

  ! a solid without a subtable uses the default (if given)
  IF (IsSpecGiven(obj%spec(1))) THEN
    WHERE (obj%matSpec .EQ. 0) obj%matSpec = 1
  END IF

  NULLIFY (sub)
END SUBROUTINE ImportSpecs

!----------------------------------------------------------------------------
!                                                           CountSolidSpecs
!----------------------------------------------------------------------------

!> Number of solid subtables: keys that name a solid

FUNCTION CountSolidSpecs(obj, keys) RESULT(ans)
  CLASS(RayleighDamping_), INTENT(IN) :: obj
  TYPE(toml_key), INTENT(IN) :: keys(:)
  INTEGER(I4B) :: ans

  INTEGER(I4B) :: ii

  ans = 0

  key_loop: DO ii = 1, SIZE(keys)
    IF (.NOT. IsSolidKey(keys(ii)%key)) CYCLE key_loop
    IF (SolidIndex(obj, keys(ii)%key) .GT. 0) ans = ans + 1
  END DO key_loop

END FUNCTION CountSolidSpecs

!----------------------------------------------------------------------------
!                                                                  CheckKeys
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
!> A key that is neither an entry of the default nor a solid name is a
! configuration error

SUBROUTINE CheckKeys(obj, keys)
  CLASS(RayleighDamping_), INTENT(IN) :: obj
  TYPE(toml_key), INTENT(IN) :: keys(:)

  CHARACTER(*), PARAMETER :: myName = "CheckKeys()"
  INTEGER(I4B) :: ii

  key_loop: DO ii = 1, SIZE(keys)
    IF (.NOT. IsSolidKey(keys(ii)%key)) CYCLE key_loop
    IF (SolidIndex(obj, keys(ii)%key) .GT. 0) CYCLE key_loop
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: [rayleighDamping.'// &
                      keys(ii)%key//']: '//keys(ii)%key//' is not '// &
                      'frequency, dampingRatio, alpha, beta or the '// &
                      'name of a solid material (solidMaterialNames; '// &
                      'without materialNames only the default spec '// &
                      'is allowed).')
    RETURN
  END DO key_loop

END SUBROUTINE CheckKeys
#endif

!----------------------------------------------------------------------------
!                                                                ImportSpec
!----------------------------------------------------------------------------

!> dampingRatio, alpha and beta of one spec; a debug build reports both
! forms in one spec

SUBROUTINE ImportSpec(sp, node)
  TYPE(RayleighSpec_), INTENT(INOUT) :: sp
  TYPE(toml_table), INTENT(INOUT) :: node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportSpec()"
#endif

  CALL ImportFunc(node=node, key="dampingRatio", sp=sp, &
                  func=sp%ratio, isGiven=sp%isRatio)
  CALL ImportFunc(node=node, key="alpha", sp=sp, func=sp%alpha, &
                  isGiven=sp%isAlpha)
  CALL ImportFunc(node=node, key="beta", sp=sp, func=sp%beta, &
                  isGiven=sp%isBeta)

#ifdef DEBUG_VER
  IF (sp%isRatio .AND. (sp%isAlpha .OR. sp%isBeta)) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: [rayleighDamping] '// &
                      'spec '//sp%name%chars()//' gives dampingRatio '// &
                      'and alpha or beta; give either dampingRatio '// &
                      '(alpha and beta are computed) or alpha and beta.')
  END IF
#endif

END SUBROUTINE ImportSpec

!----------------------------------------------------------------------------
!                                                              CheckSpecKeys
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
!> A solid subtable holds only the entries of a spec

SUBROUTINE CheckSpecKeys(name, node)
  CHARACTER(*), INTENT(IN) :: name
  TYPE(toml_table), INTENT(INOUT) :: node

  CHARACTER(*), PARAMETER :: myName = "CheckSpecKeys()"
  TYPE(toml_key), ALLOCATABLE :: keys(:)
  INTEGER(I4B) :: ii

  CALL node%get_keys(keys)
  key_loop: DO ii = 1, SIZE(keys)
    IF (IsSpecKey(keys(ii)%key)) CYCLE key_loop
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: [rayleighDamping.'// &
                      name//'.'//keys(ii)%key//']: a solid can '// &
                      'give dampingRatio, alpha or beta only.')
    RETURN
  END DO key_loop

END SUBROUTINE CheckSpecKeys
#endif

!----------------------------------------------------------------------------
!                                                                 ImportFunc
!----------------------------------------------------------------------------

!> One function of a spec, if the key is present: a scalar constant or
! a function of space

SUBROUTINE ImportFunc(node, key, sp, func, isGiven)
  TYPE(toml_table), INTENT(INOUT) :: node
  CHARACTER(*), INTENT(IN) :: key
  TYPE(RayleighSpec_), INTENT(INOUT) :: sp
  TYPE(UserFunction_), INTENT(INOUT) :: func
  LOGICAL(LGT), INTENT(OUT) :: isGiven

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportFunc()"
#endif
  TYPE(toml_table), POINTER :: sub
  INTEGER(I4B) :: origin, STAT, argType

  sub => NULL()
  CALL toml_get(node, key, sub, origin=origin, requested=math%no, &
                STAT=STAT)
  isGiven = ASSOCIATED(sub)
  IF (.NOT. isGiven) RETURN

  CALL func%ImportFromToml(table=sub)
  NULLIFY (sub)

  argType = func%GetArgType()
  IF (argType .EQ. TypeFieldOpt%space) sp%isVarying = math%yes

#ifdef DEBUG_VER
  IF (argType .NE. TypeFieldOpt%space .AND. &
      argType .NE. TypeFieldOpt%constant) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: [rayleighDamping] '// &
                      key//' of spec '//sp%name%chars()//' should '// &
                      'have argType Constant or Space: the damping '// &
                      'matrix is assembled once.')
    RETURN
  END IF

  IF (func%GetReturnType() .NE. TypeFieldOpt%scalar) THEN
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: [rayleighDamping] '// &
                      key//' of spec '//sp%name%chars()//' should '// &
                      'have returnType = "Scalar".')
  END IF
#endif

END SUBROUTINE ImportFunc

!----------------------------------------------------------------------------
!                                                            ImportFrequency
!----------------------------------------------------------------------------

!> frequency = [f1, f2] (Hz) at the top of the table, needed by
! dampingRatio; omega = 2 pi f

SUBROUTINE ImportFrequency(obj, node)
  CLASS(RayleighDamping_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportFrequency()"
  LOGICAL(LGT) :: isok
#endif
  REAL(DFP), ALLOCATABLE :: freq(:)
  INTEGER(I4B) :: origin, STAT
  LOGICAL(LGT) :: isFound, isRatio

  isRatio = ANY(obj%spec(:)%isRatio)
  CALL GetValue(table=node, key="frequency", VALUE=freq, origin=origin, &
                stat=STAT, isFound=isFound)

#ifdef DEBUG_VER
  IF (.NOT. isRatio .AND. isFound) THEN
    CALL e%RaiseWarning(modName//'::'//myName//' - '// &
                        '[rayleighDamping] frequency is used '// &
                        'only with dampingRatio; it is ignored.')
  END IF
#endif

#ifdef DEBUG_VER
  IF (isRatio) THEN
    isok = isFound
    IF (isok) isok = SIZE(freq) .EQ. 2
    IF (isok) isok = freq(1) .GE. math%zero .AND. freq(2) .GT. freq(1)
    IF (.NOT. isok) THEN
      CALL e%RaiseError(modName//'::'//myName//' - '// &
                        '[CONFIG ERROR] :: [rayleighDamping] '// &
                        'dampingRatio needs frequency = [f1, f2] (Hz) '// &
                        'with 0 <= f1 < f2.')
      RETURN
    END IF
  END IF
#endif

  IF (isRatio) obj%omega = math%two_pi * freq(1:2)

END SUBROUTINE ImportFrequency

!----------------------------------------------------------------------------
!                                                                 IsSpecKey
!----------------------------------------------------------------------------

!> True for the entries of a spec

PURE FUNCTION IsSpecKey(key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: key
  LOGICAL(LGT) :: ans

  ans = key .EQ. "dampingRatio" .OR. key .EQ. "alpha" .OR. key .EQ. "beta"
END FUNCTION IsSpecKey

!----------------------------------------------------------------------------
!                                                                 IsSolidKey
!----------------------------------------------------------------------------

!> True for a key of the top of the table that should name a solid: not
! an entry of a spec and not frequency

PURE FUNCTION IsSolidKey(key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: key
  LOGICAL(LGT) :: ans

  ans = .NOT. (IsSpecKey(key) .OR. key .EQ. "frequency")
END FUNCTION IsSolidKey

!----------------------------------------------------------------------------
!                                                               IsSpecGiven
!----------------------------------------------------------------------------

!> True if the spec gives a function

PURE FUNCTION IsSpecGiven(sp) RESULT(ans)
  TYPE(RayleighSpec_), INTENT(IN) :: sp
  LOGICAL(LGT) :: ans

  ans = sp%isRatio .OR. sp%isAlpha .OR. sp%isBeta
END FUNCTION IsSpecGiven

!----------------------------------------------------------------------------
!                                                                 SolidIndex
!----------------------------------------------------------------------------

!> Material number of a solid name, 0 if it is not a solid

FUNCTION SolidIndex(obj, name) RESULT(ans)
  CLASS(RayleighDamping_), INTENT(IN) :: obj
  CHARACTER(*), INTENT(IN) :: name
  INTEGER(I4B) :: ans

  INTEGER(I4B) :: ii

  ans = 0
  IF (.NOT. obj%isNamed) RETURN
  DO ii = 1, SIZE(obj%matName)
    IF (obj%matName(ii)%chars() .EQ. name) THEN
      ans = ii
      RETURN
    END IF
  END DO

END FUNCTION SolidIndex

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_EvaluateCoeff1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_EvaluateCoeff1()"
#endif

INTEGER(I4B) :: nelem
INTEGER(I4B), ALLOCATABLE :: elemMat(:), ncol(:), blockShape(:, :)
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

nelem = mesh%GetTotalElements()

#ifdef DEBUG_VER
isok = ALLOCATED(obj%matSpec)
CALL AssertError1(isok, myName, "call ImportFromToml first.")
IF (obj%IsVarying()) THEN
  isok = quadField%IsInitiated()
  CALL AssertError1(isok, myName, "quadField is not initiated, it "// &
                    "should hold the coordinates of the quadrature "// &
                    "points.")
END IF
#endif

ALLOCATE (elemMat(nelem), ncol(nelem))
CALL ElementMaterial(obj=obj, mesh=mesh, medium=medium, ans=elemMat)
CALL ElementColumns(obj=obj, quadField=quadField, elemMat=elemMat, &
                    ans=ncol)

! one vector field on the quadrature points: block [2, ncol(iel)] per
! element, row 1 alpha, row 2 beta
ALLOCATE (blockShape(2, nelem))
blockShape(1, :) = 2
blockShape(2, :) = ncol

CALL obj%MeshField_%Initiate( &
  name="rayleighCoeff", fieldType=TypeFieldOpt%normal, &
  engine=engineopt%native_serial, defineOn=TypeFieldOpt%quadrature, &
  varType=TypeFieldOpt%space, RANK=TypeFieldOpt%vector, &
  elemShape=blockShape, mesh=mesh)

CALL FillField(obj=obj, quadField=quadField, elemMat=elemMat, ncol=ncol)

#ifdef DEBUG_VER
CALL CheckNegative(obj=obj, quadField=quadField, elemMat=elemMat, &
                   ncol=ncol)
#endif

DEALLOCATE (elemMat, ncol, blockShape)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_EvaluateCoeff1

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_EvaluateCoeff2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_EvaluateCoeff2()"
#endif

CLASS(AbstractMesh_), POINTER :: mesh
TYPE(MeshField_) :: quadField
LOGICAL(LGT) :: isVarying

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

mesh => fedof%GetMeshPointer()

! the quadrature points are needed only by a function of space
isVarying = obj%IsVarying()
IF (isVarying) THEN
  CALL InitiateQuadraturePoints(obj=quadField, fedof=fedof, mesh=mesh, &
                                geofedof=geofedof, &
                                engine=engineopt%native_serial)
END IF

CALL obj%EvaluateCoeff(mesh=mesh, medium=medium, quadField=quadField)

IF (isVarying) CALL quadField%DEALLOCATE()
NULLIFY (mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_EvaluateCoeff2

!----------------------------------------------------------------------------
!                                                             ElementColumns
!----------------------------------------------------------------------------

!> Columns of every element in the field: 0 without damping, 1 if the
! spec of its solid does not vary in space, else its number of
! quadrature points, the second entry of its block shape [3, nips] in
! quadField

SUBROUTINE ElementColumns(obj, quadField, elemMat, ans)
  CLASS(RayleighDamping_), INTENT(IN) :: obj
  TYPE(MeshField_), INTENT(IN) :: quadField
  INTEGER(I4B), INTENT(IN) :: elemMat(:)
  INTEGER(I4B), INTENT(INOUT) :: ans(:)

  INTEGER(I4B) :: iel, tsize, blockShape(4)

  ans = 0

  iel_loop: DO iel = 1, SIZE(elemMat)
    IF (elemMat(iel) .EQ. 0) CYCLE iel_loop
    ans(iel) = 1
    IF (.NOT. obj%spec(obj%matSpec(elemMat(iel)))%isVarying) THEN
      CYCLE iel_loop
    END IF
    CALL quadField%GetShape(globalElement=iel, islocal=math%yes, &
                            ans=blockShape, tsize=tsize)
    ans(iel) = blockShape(tsize)
  END DO iel_loop

END SUBROUTINE ElementColumns

!----------------------------------------------------------------------------
!                                                            ElementMaterial
!----------------------------------------------------------------------------

!> Solid of every element with damping, 0 otherwise. Without names,
! every element with a material gets the one slot of all solids.

SUBROUTINE ElementMaterial(obj, mesh, medium, ans)
  CLASS(RayleighDamping_), INTENT(IN) :: obj
  CLASS(AbstractMesh_), INTENT(IN) :: mesh
  INTEGER(I4B), INTENT(IN) :: medium
  INTEGER(I4B), INTENT(INOUT) :: ans(:)

  INTEGER(I4B) :: iel, imat

  ans = 0

  iel_loop: DO iel = 1, SIZE(ans)
    IF (.NOT. mesh%isElementActive(globalElement=iel, islocal=math%yes)) THEN
      CYCLE iel_loop
    END IF
    imat = mesh%GetMaterial(medium=medium, globalElement=iel, &
                            islocal=math%yes)
    IF (imat .LT. 1) CYCLE iel_loop
    IF (.NOT. obj%isNamed) imat = 1
    IF (imat .GT. SIZE(obj%matSpec)) CYCLE iel_loop
    IF (obj%matSpec(imat) .GT. 0) ans(iel) = imat
  END DO iel_loop

END SUBROUTINE ElementMaterial

!----------------------------------------------------------------------------
!                                                                  FillField
!----------------------------------------------------------------------------

!> Values of every element: the spec of its solid at the points of the
! element, or, if the spec does not vary, its value at the origin
! (evaluated once per solid)

SUBROUTINE FillField(obj, quadField, elemMat, ncol)
  CLASS(RayleighDamping_), INTENT(INOUT) :: obj
  TYPE(MeshField_), INTENT(INOUT) :: quadField
  INTEGER(I4B), INTENT(IN) :: elemMat(:)
  INTEGER(I4B), INTENT(IN) :: ncol(:)

  INTEGER(I4B) :: iel, imat, ispec, np, nmat, nrow, nc
  LOGICAL(LGT), ALLOCATABLE :: isConstDone(:)
  REAL(DFP), ALLOCATABLE :: ab(:, :), cval(:, :), xij(:, :)

  nmat = SIZE(obj%matSpec)
  ALLOCATE (ab(2, MAX(MAXVAL(ncol), 1)), cval(2, nmat), isConstDone(nmat))
  isConstDone = math%no
  IF (obj%IsVarying()) THEN
    ALLOCATE (xij(3, MAX(quadField%GetMaxNNE(), SIZE(ab, 2))))
  END IF

  iel_loop: DO iel = 1, SIZE(elemMat)
    imat = elemMat(iel)
    IF (imat .EQ. 0) CYCLE iel_loop
    ispec = obj%matSpec(imat)
    np = ncol(iel)

    IF (obj%spec(ispec)%isVarying) THEN
      CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                          nrow=nrow, ncol=nc, &
                                          islocal=math%yes)
      CALL EvalSpec(obj=obj, ispec=ispec, xij=xij(1:3, 1:np), &
                    ans=ab(1:2, 1:np))
    ELSE
      IF (.NOT. isConstDone(imat)) THEN
        CALL EvalConstant(obj=obj, ispec=ispec, ab=cval(1:2, imat))
        isConstDone(imat) = math%yes
      END IF
      ab(1:2, 1) = cval(1:2, imat)
    END IF

    CALL obj%SetElementValue(globalElement=iel, islocal=math%yes, &
                             val=ab(1:2, 1:np))
  END DO iel_loop

  DEALLOCATE (ab, cval, isConstDone)
  IF (ALLOCATED(xij)) DEALLOCATE (xij)
END SUBROUTINE FillField

!----------------------------------------------------------------------------
!                                                               EvalConstant
!----------------------------------------------------------------------------

!> alpha, beta of a spec that does not vary, evaluated at the origin

SUBROUTINE EvalConstant(obj, ispec, ab)
  CLASS(RayleighDamping_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: ispec
  REAL(DFP), INTENT(INOUT) :: ab(2)

  REAL(DFP) :: xij(3, 1), val(2, 1)

  xij = math%zero
  CALL EvalSpec(obj=obj, ispec=ispec, xij=xij, ans=val)
  ab = val(1:2, 1)
END SUBROUTINE EvalConstant

!----------------------------------------------------------------------------
!                                                              CheckNegative
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
!> A negative alpha or beta in the field is a configuration error. The
! message names the first solid with negative values, their number and
! the first point (the origin for a spec that does not vary).

SUBROUTINE CheckNegative(obj, quadField, elemMat, ncol)
  CLASS(RayleighDamping_), INTENT(INOUT) :: obj
  TYPE(MeshField_), INTENT(INOUT) :: quadField
  INTEGER(I4B), INTENT(IN) :: elemMat(:)
  INTEGER(I4B), INTENT(IN) :: ncol(:)

  CHARACTER(*), PARAMETER :: myName = "CheckNegative()"
  INTEGER(I4B) :: iel, imat, ip, nrow, nc, mrow, mcol, nmat
  INTEGER(I4B), ALLOCATABLE :: nbad(:)
  REAL(DFP), ALLOCATABLE :: ab(:, :), xij(:, :), first(:, :)

  nmat = SIZE(obj%matSpec)
  ALLOCATE (ab(2, MAX(MAXVAL(ncol), 1)), nbad(nmat), first(5, nmat), &
            xij(3, MAX(MAXVAL(ncol), 1)))
  nbad = 0
  first = math%zero

  iel_loop: DO iel = 1, SIZE(elemMat)
    imat = elemMat(iel)
    IF (imat .EQ. 0) CYCLE iel_loop
    CALL obj%GetElementValue_(globalElement=iel, islocal=math%yes, &
                              ans=ab, nrow=nrow, ncol=nc)
    point_loop: DO ip = 1, nc
      IF (ALL(ab(1:2, ip) .GE. math%zero)) CYCLE point_loop
      IF (nbad(imat) .EQ. 0) THEN
        xij(1:3, ip) = math%zero
        IF (nc .GT. 1) THEN
          CALL quadField%GetSpaceVectorField_(globalElement=iel, ans=xij, &
                                              nrow=mrow, ncol=mcol, &
                                              islocal=math%yes)
        END IF
        first(1:5, imat) = [xij(1:3, ip), ab(1:2, ip)]
      END IF
      nbad(imat) = nbad(imat) + 1
    END DO point_loop
  END DO iel_loop

  mat_loop: DO imat = 1, nmat
    IF (nbad(imat) .EQ. 0) CYCLE mat_loop
    CALL e%RaiseError(modName//'::'//myName//' - '// &
                      '[CONFIG ERROR] :: [rayleighDamping] '// &
                      'negative alpha or beta in solid '// &
                      obj%matName(imat)%chars()//' at '// &
                      ToString(nbad(imat))//' values, the first at ('// &
                      ToString(first(1, imat))//', '// &
                      ToString(first(2, imat))//', '// &
                      ToString(first(3, imat))//'): alpha = '// &
                      ToString(first(4, imat))//', beta = '// &
                      ToString(first(5, imat))//' (a negative '// &
                      'dampingRatio gives negative values).')
    EXIT mat_loop
  END DO mat_loop

  DEALLOCATE (ab, nbad, first, xij)
END SUBROUTINE CheckNegative
#endif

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

obj%isDamped = math%no
obj%isAlpha = math%no
obj%isNamed = math%no
obj%omega = math%zero
IF (ALLOCATED(obj%spec)) DEALLOCATE (obj%spec)
IF (ALLOCATED(obj%matSpec)) DEALLOCATE (obj%matSpec)
IF (ALLOCATED(obj%matName)) DEALLOCATE (obj%matName)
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
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Vector()"
#endif
#include "../../include/deallocate_vector.F90"
END PROCEDURE obj_Deallocate_Vector

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate_Ptr_Vector
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Deallocate_Ptr_Vector()"
#endif
#include "../../include/deallocate_vector_ptr.F90"
END PROCEDURE obj_Deallocate_Ptr_Vector

!----------------------------------------------------------------------------
!                                                                  EvalSpec
!----------------------------------------------------------------------------

!> alpha (ans(1, ip)) and beta (ans(2, ip)) of a spec at the points
! xij(1:3, ip). Form 1 converts the damping ratio with omega; form 2
! evaluates alpha and beta. Missing functions give 0. A function of
! space takes (x, y, z, t), as in the BC classes; t is a dummy 0.

SUBROUTINE EvalSpec(obj, ispec, xij, ans)
  CLASS(RayleighDamping_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: ispec
  REAL(DFP), INTENT(IN) :: xij(:, :)
  REAL(DFP), INTENT(INOUT) :: ans(:, :)

  INTEGER(I4B) :: np, nrow, tsize
  REAL(DFP) :: wsum, xyzt(4, SIZE(xij, 2))

  np = SIZE(xij, 2)
  nrow = MIN(SIZE(xij, 1), 3)
  xyzt = math%zero
  xyzt(1:nrow, 1:np) = xij(1:nrow, 1:np)
  ans(1:2, 1:np) = math%zero

  ! form 1: the damping ratio xi goes to row 2, then alpha and beta
  IF (obj%spec(ispec)%isRatio) THEN
    CALL obj%spec(ispec)%ratio%GetScalarValue_(val=ans(2, 1:np), &
                                               tsize=tsize, args=xyzt)
    wsum = obj%omega(1) + obj%omega(2)
    ans(1, 1:np) = math%two * ans(2, 1:np) * obj%omega(1) * obj%omega(2) &
                   /wsum
    ans(2, 1:np) = math%two * ans(2, 1:np) / wsum
  END IF

  IF (obj%spec(ispec)%isAlpha) THEN
    CALL obj%spec(ispec)%alpha%GetScalarValue_(val=ans(1, 1:np), &
                                               tsize=tsize, args=xyzt)
  END IF

  IF (obj%spec(ispec)%isBeta) THEN
    CALL obj%spec(ispec)%beta%GetScalarValue_(val=ans(2, 1:np), &
                                              tsize=tsize, args=xyzt)
  END IF
END SUBROUTINE EvalSpec

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ConstructorMethods
