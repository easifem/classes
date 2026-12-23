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

SUBMODULE(BasisOpt_Class) TomlMethods
USE BaseInterpolation_Method, ONLY: BaseType_ToChar
USE BaseInterpolation_Method, ONLY: BaseType_ToInteger
USE BaseInterpolation_Method, ONLY: InterpolationPoint_ToInteger
USE Display_Method, ONLY: Display
USE FEVariable_Method, ONLY: FEVariable_ToInteger
USE GlobalData, ONLY: CHAR_LF
USE InterpolationUtility, ONLY: RefElemDomain
USE ReferenceElement_Method, ONLY: ElementTopology
USE ReferenceElement_Method, ONLY: ElementType
USE ReferenceElement_Method, ONLY: GetElementIndex
USE ReferenceElement_Method, ONLY: GetTotalEdges
USE ReferenceElement_Method, ONLY: RefCoord_
USE ReferenceElement_Method, ONLY: XiDimension
USE StringUtility, ONLY: UpperCase
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_serialize
USE TomlUtility, ONLY: GetValue
USE TomlUtility, ONLY: GetValue_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BasisOpt_Class@TomlMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                             ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml1()"
#endif
INTEGER(I4B) :: ii, jj, STAT, origin
LOGICAL(LGT) :: isok
TYPE(String) :: astr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%DEALLOCATE()
obj%isInit = .TRUE.

CALL ImportBaseInterpolationFromToml(obj=obj, table=table, &
                                     origin=origin, STAT=STAT)
CALL ImportBaseContinuityFromToml(obj=obj, table=table, &
                                  origin=origin, STAT=STAT)
CALL ImportIpTypeFromToml(obj=obj, table=table, origin=origin, STAT=STAT)
CALL ImportBasisTypeFromToml(obj=obj, table=table, origin=origin, STAT=STAT)
CALL ImportAlphaFromToml(obj=obj, table=table, origin=origin, STAT=STAT)
CALL ImportBetaFromToml(obj=obj, table=table, origin=origin, STAT=STAT)
CALL ImportLambdaFromToml(obj=obj, table=table, origin=origin, STAT=STAT)
CALL ImportBrokenSpaceFromToml(obj=obj, table=table, &
                               origin=origin, STAT=STAT)
CALL ImportFeTypeFromToml(obj=obj, table=table, origin=origin, STAT=STAT)
CALL ImportElemTypeFromToml(obj=obj, table=table, origin=origin, STAT=STAT)

isok = PRESENT(nsd)
IF (isok) obj%nsd = nsd

isok = PRESENT(elemType)
IF (isok) THEN
  obj%elemType = elemType
  obj%topoType = ElementTopology(elemType)
  obj%xidim = XiDimension(obj%topoType)
  astr = RefElemDomain(elemType=obj%topoType, &
                       baseContinuity=obj%baseContinuity, &
                       baseInterpol=obj%baseInterpolation)
  obj%refelemDomain = astr%Slice(1, 1)
  astr = ""
  CALL RefCoord_(elemType=obj%topoType, ans=obj%refelemCoord, &
                 nrow=ii, ncol=jj, refelem=obj%refelemDomain)
  obj%elemIndx = GetElementIndex(obj%topoType)
END IF

! The orders need the topology and the broken-space flag
CALL ImportOrderFromToml(obj=obj, table=table, origin=origin, STAT=STAT)

CALL ImportQuadOptFromToml(obj=obj, table=table, origin=origin, STAT=STAT)

astr = ""

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml1

!----------------------------------------------------------------------------
!                                                         ImportOrderFromToml
!----------------------------------------------------------------------------

! Reads the order and orientation keys and calls SetOrder.
! A key that is missing leaves its variable unallocated, so SetOrder sees
! an absent argument.
SUBROUTINE ImportOrderFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  INTEGER(I4B), ALLOCATABLE :: order, anisoOrder(:), cellOrder(:), &
                               faceOrder(:, :), edgeOrder(:), &
                               cellOrient(:), faceOrient(:, :), edgeOrient(:)
  INTEGER(I4B) :: temp, tOrder(3), tOrient(3), tAniso, tFace, tEdge
  LOGICAL(LGT) :: isFound, isok

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportOrderFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ! FEDOF passes its own table, in which order can also be an array or a
  ! file name with one order for each element. The scalar version of
  ! GetValue does not find such a value.
  CALL GetValue(table=table, key="order", VALUE=temp, default_value=0_I4B, &
                origin=origin, STAT=STAT, isFound=isFound)
  IF (isFound) order = temp

  tFace = obj%GetTotalFace()
  tEdge = GetTotalEdges(obj%topoType)

  CALL GetEntityVector(table=table, key="anisoOrder", VALUE=anisoOrder, &
                       maxSize=3_I4B, tEntity=obj%xidim, fill=0_I4B, &
                       tsize=tAniso, origin=origin, STAT=STAT)

  CALL GetEntityVector(table=table, key="cellOrder", VALUE=cellOrder, &
                       maxSize=3_I4B, tEntity=obj%xidim, fill=0_I4B, &
                       tsize=tOrder(1), origin=origin, STAT=STAT)
  CALL GetEntityMatrix(table=table, key="faceOrder", VALUE=faceOrder, &
                       maxSize=eleminfo%maxFaces, tEntity=tFace, fill=0_I4B, &
                       tsize=tOrder(2), origin=origin, STAT=STAT)
  CALL GetEntityVector(table=table, key="edgeOrder", VALUE=edgeOrder, &
                       maxSize=eleminfo%maxEdges, tEntity=tEdge, fill=0_I4B, &
                       tsize=tOrder(3), origin=origin, STAT=STAT)

  CALL GetEntityVector(table=table, key="cellOrient", VALUE=cellOrient, &
                       maxSize=3_I4B, tEntity=obj%xidim, fill=1_I4B, &
                       tsize=tOrient(1), origin=origin, STAT=STAT)
  CALL GetEntityMatrix(table=table, key="faceOrient", VALUE=faceOrient, &
                       maxSize=eleminfo%maxFaces, tEntity=tFace, fill=1_I4B, &
                       tsize=tOrient(2), origin=origin, STAT=STAT)
  CALL GetEntityVector(table=table, key="edgeOrient", VALUE=edgeOrient, &
                       maxSize=eleminfo%maxEdges, tEntity=tEdge, fill=1_I4B, &
                       tsize=tOrient(3), origin=origin, STAT=STAT)

  ! Without an order for its family, the object keeps zero orders
  SELECT CASE (obj%baseInterpolation(1:1))
  CASE ("L")
    isok = ALLOCATED(order) .OR. ALLOCATED(anisoOrder)
  CASE ("H")
    isok = ALLOCATED(cellOrder) .OR. ALLOCATED(faceOrder) .OR. &
           ALLOCATED(edgeOrder)
  CASE DEFAULT
    isok = math%no
  END SELECT

  ! The number of DOFs depends on the topology
  isok = isok .AND. (obj%topoType .NE. 0_I4B)

  IF (isok) THEN
    ! Orders and orientations share one size, GetEntityVector and
    ! GetEntityMatrix fill the entries up to maxSize
    tOrder = MAX(tOrder, tOrient)
    CALL obj%SetOrder( &
      order=order, anisoOrder=anisoOrder, cellOrder=cellOrder, &
      faceOrder=faceOrder, edgeOrder=edgeOrder, cellOrient=cellOrient, &
      faceOrient=faceOrient, edgeOrient=edgeOrient, tcell=tOrder(1), &
      tface=tOrder(2), tedge=tOrder(3))
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportOrderFromToml

!----------------------------------------------------------------------------
!                                                             GetEntityVector
!----------------------------------------------------------------------------

! Reads an integer vector with one entry for each entity.
! A single value goes to all maxSize entries, and tsize is then tEntity.
! Otherwise tsize is the number of values, and fill goes to the rest.
! VALUE stays unallocated and tsize is 0 if the key is missing.
SUBROUTINE GetEntityVector(table, key, VALUE, maxSize, tEntity, fill, &
                           tsize, origin, STAT)
  TYPE(toml_table), INTENT(INOUT) :: table
  CHARACTER(*), INTENT(IN) :: key
  INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: VALUE(:)
  INTEGER(I4B), INTENT(IN) :: maxSize, tEntity, fill
  INTEGER(I4B), INTENT(OUT) :: tsize
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  INTEGER(I4B), ALLOCATABLE :: temp(:)
  LOGICAL(LGT) :: isFound

  tsize = 0
  CALL GetValue(table=table, key=key, VALUE=temp, origin=origin, &
                STAT=STAT, isFound=isFound)
  IF (.NOT. isFound) RETURN
  IF (SIZE(temp) .EQ. 0) RETURN

  ALLOCATE (VALUE(maxSize))

  IF (SIZE(temp) .EQ. 1) THEN
    VALUE = temp(1)
    tsize = MIN(tEntity, maxSize)
    RETURN
  END IF

  VALUE = fill
  tsize = MIN(SIZE(temp), maxSize)
  VALUE(1:tsize) = temp(1:tsize)
END SUBROUTINE GetEntityVector

!----------------------------------------------------------------------------
!                                                             GetEntityMatrix
!----------------------------------------------------------------------------

! Reads an integer matrix with one inner TOML array for each entity.
! The entity is the column of VALUE, which has the shape (3, maxSize).
! A single value goes to all entries, and tsize is then tEntity.
! An inner array of one value gives all three rows of its column.
! VALUE stays unallocated and tsize is 0 if the key is missing.
SUBROUTINE GetEntityMatrix(table, key, VALUE, maxSize, tEntity, fill, &
                           tsize, origin, STAT)
  TYPE(toml_table), INTENT(INOUT) :: table
  CHARACTER(*), INTENT(IN) :: key
  INTEGER(I4B), ALLOCATABLE, INTENT(OUT) :: VALUE(:, :)
  INTEGER(I4B), INTENT(IN) :: maxSize, tEntity, fill
  INTEGER(I4B), INTENT(OUT) :: tsize
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  INTEGER(I4B), ALLOCATABLE :: temp(:, :)
  INTEGER(I4B) :: ii, nrow
  LOGICAL(LGT) :: isFound

  tsize = 0
  CALL GetValue(table=table, key=key, VALUE=temp, origin=origin, &
                STAT=STAT, isFound=isFound)
  IF (.NOT. isFound) RETURN
  IF (SIZE(temp) .EQ. 0) RETURN

  ALLOCATE (VALUE(3, maxSize))

  IF (SIZE(temp) .EQ. 1) THEN
    VALUE = temp(1, 1)
    tsize = MIN(tEntity, maxSize)
    RETURN
  END IF

  VALUE = fill
  tsize = MIN(SIZE(temp, 1), maxSize)
  nrow = MIN(SIZE(temp, 2), 3)
  DO ii = 1, tsize
    IF (nrow .EQ. 1) THEN
      VALUE(1:3, ii) = temp(ii, 1)
    ELSE
      VALUE(1:nrow, ii) = temp(ii, 1:nrow)
    END IF
  END DO
END SUBROUTINE GetEntityMatrix

!----------------------------------------------------------------------------
!                                                           ElemTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportElemTypeFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  INTEGER(I4B) :: ii, jj
  LOGICAL(LGT) :: isFound
  TYPE(String) :: astr

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportElemTypeFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="elemType", VALUE=astr, &
                default_value="NA", &
                origin=origin, STAT=STAT, isFound=isFound)

  IF (.NOT. isFound) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    astr = ""
    RETURN
  END IF

  ! Convert the string to integer
  obj%elemType = ElementType(astr%chars())
  obj%topoType = ElementTopology(obj%elemType)
  obj%xidim = XiDimension(obj%topoType)
  astr = RefElemDomain(elemType=obj%topoType, &
                       baseContinuity=obj%baseContinuity, &
                       baseInterpol=obj%baseInterpolation)
  obj%refelemDomain = astr%Slice(1, 1)
  astr = ""
  CALL RefCoord_(elemType=obj%topoType, ans=obj%refelemCoord, &
                 nrow=ii, ncol=jj, refelem=obj%refelemDomain)
  obj%elemIndx = GetElementIndex(obj%topoType)

  astr = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportElemTypeFromToml

!----------------------------------------------------------------------------
!                                                        QuadOptNameFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportQuadOptFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound, isok
  CHARACTER(*), PARAMETER :: default_quadOptName = "quadOpt"
  TYPE(String) :: astr
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "QuadOptNameFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="quadOptName", VALUE=astr, &
                default_value=default_quadOptName, &
                origin=origin, STAT=STAT, isFound=isFound)

#ifdef DEBUG_VER
  IF (.NOT. isFound) THEN
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'quadOptName not found in toml, using default: '//astr)
  END IF
#endif

  !! Get the node from toml table with name quadOptName
  node => NULL()
  CALL toml_get(table, astr%chars(), node, origin=origin, &
                requested=.FALSE., STAT=STAT)

  isok = ASSOCIATED(node)
  IF (.NOT. isok) THEN
#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'Node with name '//astr//' is not associated'// &
                      ' quadOpt will not be imported.')

    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif

    RETURN
  END IF

  CALL obj%quadOpt%ImportFromToml(table=node, topoType=obj%topoType, &
                                  nsd=obj%nsd, xidim=obj%xidim, &
                                  refelemDomain=obj%refelemDomain, &
                                  refelemCoord=obj%refelemCoord)

  node => NULL()
  astr = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportQuadOptFromToml

!----------------------------------------------------------------------------
!                                                         HelpImportFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportBaseInterpolationFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound
  TYPE(String) :: astr

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportBaseInterpolationFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="baseInterpolation", VALUE=astr, &
                default_value=TypeBasisOpt%baseInterpolation, &
                origin=origin, STAT=STAT, isFound=isFound)

  obj%baseInterpolation = UpperCase(astr%slice(1, 4))

  astr = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportBaseInterpolationFromToml

!----------------------------------------------------------------------------
!                                                         HelpImportFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportBaseContinuityFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound
  TYPE(String) :: astr

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportBaseContinuityFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="baseContinuity", &
                VALUE=astr, &
                default_value=TypeBasisOpt%baseContinuity, &
                origin=origin, STAT=STAT, isFound=isFound)

  obj%baseContinuity = UpperCase(astr%slice(1, 2))

  astr = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportBaseContinuityFromToml

!----------------------------------------------------------------------------
!                                                             IpTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportIpTypeFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound
  TYPE(String) :: astr

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportIpTypeFromToml()"
  LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="ipType", VALUE=astr, &
                default_value=TypeBasisOpt%ipType_char, &
                origin=origin, STAT=STAT, isFound=isFound)
  obj%ipType_char = astr%chars()
  obj%ipType = InterpolationPoint_ToInteger(astr%chars())
  obj%isIpType = isFound

#ifdef DEBUG_VER
  isok = obj%ipType .GT. 0_I4B
  CALL AssertError1(isok, myName, &
                    "unknown name in the key ipType: "// &
                    astr%chars())
#endif

  astr = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportIpTypeFromToml

!----------------------------------------------------------------------------
!                                                              FeTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportFeTypeFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound
  TYPE(String) :: astr

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportFeTypeFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="feType", VALUE=astr, &
                default_value=TypeBasisOpt%feType_char, &
                origin=origin, STAT=STAT, isFound=isFound)
  obj%feType_char = astr%chars()
  obj%feType = FEVariable_ToInteger(astr%chars())

  astr = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportFeTypeFromToml

!----------------------------------------------------------------------------
!                                                             IpTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportBasisTypeFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound, isBasisTypeScalar
  TYPE(String) :: astr(3)
  INTEGER(I4B) :: tBasisType, ii, tsize

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportBasisTypeFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue_(table=table, key="basisType", &
                 VALUE=astr, tsize=tBasisType, &
                 isScalar=isBasisTypeScalar, &
                 origin=origin, STAT=STAT, isFound=isFound)

  IF (.NOT. isFound) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif

    RETURN
  END IF

  IF (isBasisTypeScalar) THEN
    obj%basisType = BaseType_ToInteger(astr(1)%chars())
  ELSE
    tsize = MIN(tBasisType, 3)
    DO ii = 1, tsize
      obj%basisType(ii) = BaseType_ToInteger(astr(ii)%chars())
    END DO
  END IF

  DO ii = 1, 3
    obj%basisType_char(ii) = BaseType_ToChar(obj%basisType(ii), &
                                             isUpper=math%yes)
    astr(ii) = ""
  END DO

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportBasisTypeFromToml

!----------------------------------------------------------------------------
!                                                             IpTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportAlphaFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound, isAlphaScalar
  REAL(DFP) :: alpha(3)
  INTEGER(I4B) :: tAlpha, ii, tsize

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportAlphaFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue_(table=table, key="alpha", VALUE=alpha, tsize=tAlpha, &
                 isScalar=isAlphaScalar, origin=origin, STAT=STAT, &
                 isFound=isFound)

  IF (.NOT. isFound) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  IF (isAlphaScalar) THEN
    obj%alpha = alpha(1)
  ELSE
    tsize = MIN(tAlpha, 3)
    DO ii = 1, tsize
      obj%alpha(ii) = alpha(ii)
    END DO
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportAlphaFromToml

!----------------------------------------------------------------------------
!                                                             IpTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportBetaFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound, isbetaScalar
  REAL(DFP) :: beta(3)
  INTEGER(I4B) :: tbeta, ii, tsize

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportBetaFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue_(table=table, key="beta", VALUE=beta, tsize=tbeta, &
                 isScalar=isbetaScalar, origin=origin, STAT=STAT, &
                 isFound=isFound)

  IF (.NOT. isFound) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  IF (isbetaScalar) THEN
    obj%beta = beta(1)
  ELSE
    tsize = MIN(tbeta, 3)
    DO ii = 1, tsize
      obj%beta(ii) = beta(ii)
    END DO
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportBetaFromToml

!----------------------------------------------------------------------------
!                                                             IpTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportLambdaFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin, STAT

  ! internal variables
  LOGICAL(LGT) :: isFound, islambdaScalar
  REAL(DFP) :: lambda(3)
  INTEGER(I4B) :: tlambda, ii, tsize

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportlambdaFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue_(table=table, key="lambda", VALUE=lambda, tsize=tlambda, &
                 isScalar=islambdaScalar, origin=origin, STAT=STAT, &
                 isFound=isFound)

  IF (.NOT. isFound) THEN
#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif
    RETURN
  END IF

  IF (islambdaScalar) THEN
    obj%lambda = lambda(1)
  ELSE
    tsize = MIN(tlambda, 3)
    DO ii = 1, tsize
      obj%lambda(ii) = lambda(ii)
    END DO
  END IF

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportLambdaFromToml

!----------------------------------------------------------------------------
!                                                             IpTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ImportBrokenSpaceFromToml(obj, table, origin, STAT)
  CLASS(BasisOpt_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(INOUT) :: origin
  INTEGER(I4B), INTENT(INOUT) :: STAT
  ! internal variables
  LOGICAL(LGT) :: isFound

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ImportBrokenSpaceFromToml()"
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="brokenSpace", VALUE=obj%isBrokenSpace, &
                default_value=math%no, origin=origin, STAT=STAT, &
                isFound=isFound)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ImportBrokenSpaceFromToml

!----------------------------------------------------------------------------
!                                                              ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
#endif

LOGICAL(LGT) :: isok
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START]')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=.FALSE., &
              STAT=STAT)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
                  'following error occured while reading '// &
                  'the toml file :: cannot find ['//tomlName// &
                  "] table in config.")
#endif

isok = PRESENT(printToml)
IF (isok) isok = printToml
IF (isok) THEN
  CALL Display(toml_serialize(node), "toml config = "//CHAR_LF)
END IF

CALL obj%ImportFromToml(table=node, elemType=elemType, nsd=nsd)

node => NULL()
IF (ALLOCATED(table)) DEALLOCATE (table)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END]')
#endif
END PROCEDURE obj_ImportFromToml2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods
