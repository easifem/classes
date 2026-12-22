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

SUBMODULE(AbstractNodeField_Class) TomlMethods
USE DirichletBC_Class, ONLY: DirichletBCImportFromToml
USE Display_Method, ONLY: ToString
USE EngineOpt_Class, ONLY: TypeEngineName => TypeEngineOpt
USE FieldOpt_Class, ONLY: TypeField => TypeFieldOpt
USE NeumannBC_Class, ONLY: NeumannBCImportFromToml
USE ReallocateUtility, ONLY: Reallocate
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_get => get_value
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "AbstractNodeField_Class@TomlMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                          ReadOptsFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadOptsFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadOptsFromToml1()"
#endif

TYPE(String) :: astr
INTEGER(I4B), ALLOCATABLE :: compo(:)
LOGICAL(LGT) :: isScalar

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ReadNameFromToml(table=table, name=astr)
name = astr%chars()

CALL ReadEngineFromToml(table=table, engine=astr)
engine = astr%chars()
astr = ""

CALL ReadFieldTypeFromToml(table=table, fieldType=fieldType)

CALL ReadSpaceCompoFromToml(table=table, spaceCompo=compo, &
                            isSpaceCompo=isSpaceCompo, &
                            isSpaceCompoScalar=isScalar)
spaceCompo = math%one_i
IF (isSpaceCompo) spaceCompo = compo(1)

CALL ReadTimeCompoFromToml(table=table, timeCompo=compo, &
                           isTimeCompo=isTimeCompo, &
                           isTimeCompoScalar=isScalar)
timeCompo = math%one_i
IF (isTimeCompo) timeCompo = compo(1)

IF (ALLOCATED(compo)) DEALLOCATE (compo)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReadOptsFromToml1

!----------------------------------------------------------------------------
!                                                         ReadFEDOFFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadFEDOFFromToml1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadFEDOFFromToml1()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractFieldReadFEDOFFromToml1(table=table, fedof=fedof, dom=dom)
CALL AbstractFieldReadGeoFEDOFFromToml1(table=table, fedof=geofedof, dom=dom)
CALL AbstractFieldReadTimeFEDOFFromToml1(table=table, timefedof=timefedof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReadFEDOFFromToml1

!----------------------------------------------------------------------------
!                                                            ReadOptsFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadOptsFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadOptsFromToml2()"
#endif

TYPE(String) :: astr
INTEGER(I4B), ALLOCATABLE :: compo(:)
INTEGER(I4B) :: origin, STAT, tsize
LOGICAL(LGT) :: isFound, isScalar

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL ReadNameFromToml(table=table, name=astr)
name = astr%chars()

CALL ReadEngineFromToml(table=table, engine=astr)
engine = astr%chars()
astr = ""

CALL ReadFieldTypeFromToml(table=table, fieldType=fieldType)

CALL GetValue(table=table, key="physicalVarNames", &
              VALUE=physicalVarNames, origin=origin, STAT=STAT, &
              isFound=isFound, isScalar=isScalar)

#ifdef DEBUG_VER
CALL AssertError1(isFound, myName, &
                  "physicalVarNames is not found in the table")
#endif

tsize = SIZE(physicalVarNames)

CALL ReadSpaceCompoFromToml(table=table, spaceCompo=compo, &
                            isSpaceCompo=isFound, &
                            isSpaceCompoScalar=isScalar)
CALL SetCompo(ans=spaceCompo, name="spaceCompo")

CALL ReadTimeCompoFromToml(table=table, timeCompo=compo, &
                           isTimeCompo=isFound, &
                           isTimeCompoScalar=isScalar)
CALL SetCompo(ans=timeCompo, name="timeCompo")

IF (ALLOCATED(compo)) DEALLOCATE (compo)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

CONTAINS

! one component if the key is absent, one value for all variables if the
! table has a single value
SUBROUTINE SetCompo(ans, name)
  INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: ans(:)
  !! components of each physical variable
  CHARACTER(*), INTENT(IN) :: name
  !! name of the key

  CALL Reallocate(ans, tsize)
  ans = math%one_i
  IF (.NOT. isFound) RETURN

  IF (SIZE(compo) .EQ. 1) THEN
    ans = compo(1)
    RETURN
  END IF

#ifdef DEBUG_VER
  CALL AssertError2(SIZE(compo), tsize, myName, &
                    "a=size("//name//"), b=size(physicalVarNames)")
#endif

  ans = compo(1:tsize)
END SUBROUTINE SetCompo
END PROCEDURE obj_ReadOptsFromToml2

!----------------------------------------------------------------------------
!                                                           ReadFEDOFFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadFEDOFFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadFEDOFFromToml2()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractFieldReadFEDOFFromToml2(table=table, fedof=fedof, dom=dom)
CALL AbstractFieldReadGeoFEDOFFromToml2(table=table, fedof=geofedof, dom=dom)

IF (PRESENT(timefedof)) THEN
  CALL AbstractFieldReadTimeFEDOFFromToml2(table=table, timefedof=timefedof)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReadFEDOFFromToml2

!----------------------------------------------------------------------------
!                                                           ReadFEDOFFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadFEDOFFromToml3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadFEDOFFromToml3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL AbstractFieldReadFEDOFFromToml3(table=table, fedof=fedof, dom=dom)
CALL AbstractFieldReadGeoFEDOFFromToml3(table=table, fedof=geofedof, dom=dom)

IF (PRESENT(timefedof)) THEN
  CALL AbstractFieldReadTimeFEDOFFromToml2(table=table, timefedof=timefedof)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReadFEDOFFromToml3

!----------------------------------------------------------------------------
!                                                            ReadBCFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ReadBCFromToml
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ReadBCFromToml()"
#endif

#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
! a field made by Initiate(obj2=...) shares the boundary conditions
isok = obj%isBCOwner
IF (.NOT. isok) isok = AbstractFieldBCListIsEmpty(obj)
CALL AssertError1(isok, myName, &
                  'obj shares its boundary conditions with another '// &
                  'field, it cannot read new ones')
#endif

CALL AbstractFieldReadDBCFromToml(obj=obj, table=table)
CALL AbstractFieldReadNBCFromToml(obj=obj, table=table)
CALL AbstractFieldReadPointNBCFromToml(obj=obj, table=table)

! the field owns the boundary conditions it reads
obj%isBCOwner = math%yes

! count the new boundary conditions in the next SetMaxTotalNodeNumForBC
obj%isMaxTotalNodeNumForBCSet = math%no

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ReadBCFromToml

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml2()"
LOGICAL(LGT) :: isok
#endif

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

#ifdef DEBUG_VER
isok = ALLOCATED(table)
CALL AssertError1(isok, myName, "table is not allocated from GetValue")
#endif

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=math%no, &
              STAT=STAT)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
                  "cannot find "//tomlName//" table in config.")
#endif

CALL obj%ImportFromToml(table=node, fedof=fedof, geofedof=geofedof, &
                        timefedof=timefedof, dom=dom)

node => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml2

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml3()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(math%no, myName, &
                  "this routine should be implemented by child class")
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml3

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml4()"
LOGICAL(LGT) :: isok
#endif

TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

#ifdef DEBUG_VER
isok = ALLOCATED(table)
CALL AssertError1(isok, myName, "table is not allocated from GetValue")
#endif

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=math%no, &
              STAT=STAT)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
                  "cannot find "//tomlName//" table in config.")
#endif

CALL obj%ImportFromToml(table=node, fedof=fedof, geofedof=geofedof, &
                        timefedof=timefedof, dom=dom)

node => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml4

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml5
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml5()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL AssertError1(math%no, myName, &
                  "this routine should be implemented by child class")
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml5

!----------------------------------------------------------------------------
!                                                            ImportFromToml
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ImportFromToml6
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ImportFromToml6()"
#endif
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: origin, STAT
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL GetValue(table=table, afile=afile, filename=filename)

#ifdef DEBUG_VER
isok = ALLOCATED(table)
CALL AssertError1(isok, myName, "table is not allocated from GetValue")
#endif

node => NULL()
CALL toml_get(table, tomlName, node, origin=origin, requested=math%no, &
              STAT=STAT)

#ifdef DEBUG_VER
isok = ASSOCIATED(node)
CALL AssertError1(isok, myName, &
                  "cannot find "//tomlName//" table in config.")
#endif

CALL obj%ImportFromToml(table=node, fedof=fedof, geofedof=geofedof, &
                        timefedof=timefedof, dom=dom)

node => NULL()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ImportFromToml6

!----------------------------------------------------------------------------
!                                                           ReadNameFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadNameFromToml(table, name)
  TYPE(toml_table), INTENT(INOUT) :: table
  TYPE(String), INTENT(OUT) :: name

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadNameFromToml()"
#endif

  CHARACTER(*), PARAMETER :: default_name = "field"
  INTEGER(I4B) :: origin, STAT
  LOGICAL(LGT) :: isFound

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading name ...')
#endif

  CALL GetValue(table=table, key="name", VALUE=name, &
                default_value=default_name, origin=origin, &
                STAT=STAT, isFound=isFound)

#ifdef DEBUG_VER
  CALL AssertError1(isFound, myName, &
                    "name not found in the toml file")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadNameFromToml

!----------------------------------------------------------------------------
!                                                           ReadNameFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadEngineFromToml(table, engine)
  TYPE(toml_table), INTENT(INOUT) :: table
  TYPE(String), INTENT(OUT) :: engine

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadEngineFromToml()"
#endif

  CHARACTER(*), PARAMETER :: default_engine = TypeEngineName%native_serial
  INTEGER(I4B) :: origin, STAT
  LOGICAL(LGT) :: isFound

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading engine ...')
#endif

  CALL GetValue( &
    table=table, key="engine", VALUE=engine, default_value=default_engine, &
    origin=origin, STAT=STAT, isFound=isFound)

#ifdef DEBUG_VER
  CALL AssertError1(isFound, myName, &
                    "engine not found in the toml file")
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadEngineFromToml

!----------------------------------------------------------------------------
!                                                       ReadFieldTypeFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadFieldTypeFromToml(table, fieldType)
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), INTENT(OUT) :: fieldType

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadFieldTypeFromToml()"
#endif

  CHARACTER(*), PARAMETER :: default_fieldTypeChar = TypeField%normal_char
  INTEGER(I4B) :: origin, STAT
  LOGICAL(LGT) :: isFound
  TYPE(String) :: fieldTypeChar

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading fieldType ...')
#endif
  CALL GetValue(table=table, key="fieldType", VALUE=fieldTypeChar, &
                default_value=default_fieldTypeChar, origin=origin, &
                STAT=STAT, isFound=isfound)

#ifdef DEBUG_VER
  CALL AssertError1(isFound, myName, &
                    "fieldType not found in the toml file")
#endif

  fieldType = TypeField%ToNumber(fieldTypeChar%chars())

  fieldTypeChar = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadFieldTypeFromToml

!----------------------------------------------------------------------------
!                                                     ReadSpaceCompoFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadSpaceCompoFromToml(table, spaceCompo, isSpaceCompo, &
                                  isSpaceCompoScalar)
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: spaceCompo(:)
  LOGICAL(LGT), INTENT(OUT) :: isSpaceCompo
  LOGICAL(LGT), INTENT(OUT) :: isSpaceCompoScalar

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadSpaceCompoFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading spaceCompo ...')
#endif

  CALL GetValue(table=table, key="spaceCompo", VALUE=spaceCompo, &
                origin=origin, STAT=STAT, isFound=isSpaceCompo, &
                isScalar=isSpaceCompoScalar)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadSpaceCompoFromToml

!----------------------------------------------------------------------------
!                                                     ReadTimeCompoFromToml
!----------------------------------------------------------------------------

SUBROUTINE ReadTimeCompoFromToml(table, timeCompo, isTimeCompo, &
                                 isTimeCompoScalar)
  TYPE(toml_table), INTENT(INOUT) :: table
  INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: timeCompo(:)
  LOGICAL(LGT), INTENT(OUT) :: isTimeCompo
  LOGICAL(LGT), INTENT(OUT) :: isTimeCompoScalar

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "ReadTimeCompoFromToml()"
#endif
  INTEGER(I4B) :: origin, STAT

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading timeCompo ...')
#endif

  CALL GetValue(table=table, key="timeCompo", VALUE=timeCompo, &
                origin=origin, STAT=STAT, isFound=isTimeCompo, &
                isScalar=isTimeCompoScalar)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE ReadTimeCompoFromToml

!----------------------------------------------------------------------------
!                                             AbstractFieldReadFEDOFFromToml
!----------------------------------------------------------------------------

SUBROUTINE AbstractFieldReadFEDOFFromToml1(table, fedof, dom)
  TYPE(toml_table), INTENT(INOUT) :: table
  CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof
    !! if fedof is not initiated then it will be initiated by
    !! calling fedof%ImportFromToml(node) method.
    !! where node is the table field called "space".
  CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! Abstract domain object
    !! It is needed when fedof is not initiated.
    !! When we call ImportFromToml method of fedof

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadFEDOFFromToml1()"
#endif

  CHARACTER(*), PARAMETER :: default_fedofname = "fedof"
  CHARACTER(:), ALLOCATABLE :: key
  TYPE(String) :: fedofName
  INTEGER(I4B) :: origin, STAT
  LOGICAL(LGT) :: isfedof, isok, isFound
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isfedof = fedof%IsInitiated()

  IF (isfedof) THEN

#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'fedof is already initiated, nothing to do')
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif

    RETURN
  END IF

! If fedof is NOT initiated then we will call
! fedof%ImportFromToml. The following code is for that.

#ifdef DEBUG_VER
! First lets check if mesh if given or not
  isok = PRESENT(dom)
  CALL AssertError1(isok, myName, &
                    "Mesh is not given to initiate fedof")
#endif

! Getting fedofName which is a subtable name in
! toml file that contains data for fedof
  key = "fedofName"
  CALL GetValue(table=table, key=key, VALUE=fedofName, &
                default_value=default_fedofName, origin=origin, &
                STAT=STAT, isFound=isFound)

! Get the node from toml table [subtable]
  CALL toml_get(table, fedofName%chars(), node, &
                origin=origin, requested=math%no, STAT=STAT)

#ifdef DEBUG_VER
  isok = ASSOCIATED(node)
  CALL AssertError1(isok, myName, &
                    fedofName//" node not found")
#endif

! Now we can init fedof from toml
  CALL fedof%ImportFromToml(table=node, dom=dom)

  node => NULL()
  key = ""
  fedofName = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE AbstractFieldReadFEDOFFromToml1

!----------------------------------------------------------------------------
!                                               AbstractFieldReadFEDOfromToml
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                    AbstractFieldReadFEDOFFromToml@IOMethods
!----------------------------------------------------------------------------

! This method is used by ReadFromToml methods
! If fedof is not initiated then it will be initiated by
!   calling fedof%ImportFromToml(node) method.
! In this case we will initiate different fedof for each physical
! variables

SUBROUTINE AbstractFieldReadFEDOFFromToml2(table, fedof, dom)
  TYPE(toml_table), INTENT(INOUT) :: table
  TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:)
    !! The size of fedof should be total number of physical variables
    !! If fedof is allocated then all its ptr should be associated
    !! Read docs of AbstractFieldReadFEDOFFromToml1
  CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! Read docs of AbstractFieldReadFEDOFFromToml1

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadFEDOFFromToml2()"
#endif

  CHARACTER(:), ALLOCATABLE :: key
  TYPE(String), ALLOCATABLE :: physicalVarNames(:)
  INTEGER(I4B) :: origin, STAT, tsize, ii, tPhysicalVarNames
  LOGICAL(LGT) :: isok, isfedofalloc, isPhysicalVarNames, &
                  isPhysicalVarNamesScalar, isfedof
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  key = "physicalVarNames"

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading '//key//' ...')
#endif
  CALL GetValue(table=table, key=key, VALUE=physicalVarNames, &
                origin=origin, STAT=STAT, &
                isFound=isPhysicalVarNames, isScalar=isPhysicalVarNamesScalar)
  tPhysicalVarNames = 0
  IF (isPhysicalVarNames) tPhysicalVarNames = SIZE(physicalVarNames)

  isfedofalloc = ALLOCATED(fedof)
  IF (isfedofalloc) THEN
    tsize = SIZE(fedof)

#ifdef DEBUG_VER
    isok = tsize .EQ. tPhysicalVarNames
    CALL AssertError1(isok, myName, &
                      "fedof size does not match physicalVarNames size")

    DO ii = 1, tPhysicalVarNames
      isok = ASSOCIATED(fedof(ii)%ptr)
      CALL AssertError1(isok, myName, &
                        "fedof("//ToString(ii)//")%ptr is not associated")
    END DO
#endif

  ELSE
    tsize = tPhysicalVarNames
    ALLOCATE (fedof(tsize))

    DO ii = 1, tPhysicalVarNames
      ALLOCATE (FEDOF_ :: fedof(ii)%ptr)
    END DO
  END IF

  nameloop: DO ii = 1, tPhysicalVarNames
    isfedof = fedof(ii)%ptr%IsInitiated()
    IF (isfedof) CYCLE nameloop

    ! Get the node (subtable) from toml table for each physical variable
    CALL toml_get(table, physicalVarNames(ii)%chars(), node, &
                  origin=origin, requested=math%no, STAT=STAT)

#ifdef DEBUG_VER
    isok = ASSOCIATED(node)
    CALL AssertError1(isok, myName, &
                      physicalVarNames(ii)//" node not found")
#endif

    ! Now we can init fedof from toml
    CALL AbstractFieldReadFEDOFFromToml1(table=node, fedof=fedof(ii)%ptr, &
                                         dom=dom)

  END DO nameloop

  key = ""
  DO ii = 1, tPhysicalVarNames
    physicalVarNames(ii) = ""
  END DO
  DEALLOCATE (physicalVarNames)
  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE AbstractFieldReadFEDOFFromToml2

!----------------------------------------------------------------------------
!                                             AbstractFieldReadFEDOFFromToml
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                    AbstractFieldReadFEDOFFromToml@IOMethods
!----------------------------------------------------------------------------

!   This method is used by ReadFromToml methods
! If fedof is not initiated then it will be initiated by
!   calling fedof%ImportFromToml(node) method.
! In this case we will initiate different fedof for each physical
! variables

SUBROUTINE AbstractFieldReadFEDOFFromToml3(table, fedof, dom)
  TYPE(toml_table), INTENT(INOUT) :: table
  TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:)
    !! The size of fedof should be total number of physical variables
    !! Read docs of AbstractFieldReadFEDOFFromToml1
  TYPE(AbstractDomainPointer_), INTENT(IN) :: dom(:)
    !! Read docs of AbstractFieldReadFEDOFFromToml1

! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadFEDOFFromToml3()"
#endif

  CHARACTER(:), ALLOCATABLE :: key
  TYPE(String), ALLOCATABLE :: physicalVarNames(:)
  INTEGER(I4B) :: origin, STAT, tsize, ii, tPhysicalVarNames, tmesh
  LOGICAL(LGT) :: isok, isfedofalloc, isPhysicalVarNames, &
                  isPhysicalVarNamesScalar, isfedof
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  key = "physicalVarNames"

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading '//key//' ...')
#endif

  CALL GetValue(table=table, key=key, VALUE=physicalVarNames, &
                origin=origin, STAT=STAT, &
                isFound=isPhysicalVarNames, isScalar=isPhysicalVarNamesScalar)
  tPhysicalVarNames = 0
  IF (isPhysicalVarNames) tPhysicalVarNames = SIZE(physicalVarNames)

  isfedofalloc = ALLOCATED(fedof)
  IF (isfedofalloc) THEN
    tsize = SIZE(fedof)

#ifdef DEBUG_VER
    isok = tsize .EQ. tPhysicalVarNames
    CALL AssertError1(isok, myName, &
                      "fedof size does not match physicalVarNames size")

    DO ii = 1, tsize
      isok = ASSOCIATED(fedof(ii)%ptr)
      CALL AssertError1(isok, myName, &
                        "fedof("//ToString(ii)//")%ptr is not associated")
    END DO
#endif

  ELSE
    tsize = tPhysicalVarNames
    ALLOCATE (fedof(tsize))

    DO ii = 1, tsize
      ALLOCATE (FEDOF_ :: fedof(ii)%ptr)
    END DO
  END IF

#ifdef DEBUG_VER
  tmesh = SIZE(dom)
  isok = tmesh .EQ. tsize
  CALL AssertError1(isok, myName, &
                    "mesh size does not match physicalVarNames size")

  DO ii = 1, tsize
    isok = ASSOCIATED(dom(ii)%ptr)
    CALL AssertError1(isok, myName, &
                      "mesh("//ToString(ii)//")%ptr is not associated")
  END DO
#endif

  nameloop: DO ii = 1, tPhysicalVarNames
    isfedof = fedof(ii)%ptr%IsInitiated()
    IF (isfedof) CYCLE nameloop

    ! Get the node (subtable) from toml table for each physical variable
    CALL toml_get(table, physicalVarNames(ii)%chars(), node, &
                  origin=origin, requested=math%no, STAT=STAT)

#ifdef DEBUG_VER
    isok = ASSOCIATED(node)
    CALL AssertError1(isok, myName, &
                      physicalVarNames(ii)//" node not found")
#endif

    ! Now we can init fedof from toml
    CALL AbstractFieldReadFEDOFFromToml1(table=node, fedof=fedof(ii)%ptr, &
                                         dom=dom(ii)%ptr)

  END DO nameloop

  key = ""
  DO ii = 1, tPhysicalVarNames
    physicalVarNames(ii) = ""
  END DO
  DEALLOCATE (physicalVarNames)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE AbstractFieldReadFEDOFFromToml3

!----------------------------------------------------------------------------
!                                           AbstractFieldReadGeoFEDOFFromToml
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                              AbstractFieldReadGeoFEDOFFromToml@TomlMethods
!----------------------------------------------------------------------------

!   This method is used by ReadFromToml methods
! If fedof is not initiated then it will be initiated by
! calling fedof%ImportFromToml(node) method.

SUBROUTINE AbstractFieldReadGeoFEDOFFromToml1(table, fedof, dom)
  TYPE(toml_table), INTENT(INOUT) :: table
  CLASS(FEDOF_), TARGET, INTENT(INOUT) :: fedof
    !! if fedof is not initiated then it will be initiated by
    !! calling fedof%ImportFromToml(node) method.
    !! where node is the table field called "space".
  CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! Abstract domain object
    !! It is needed when fedof is not initiated.
    !! When we call ImportFromToml method of fedof

! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadGeoFEDOFFromToml1()"
#endif

  CHARACTER(*), PARAMETER :: default_fedofname = "geofedof"
  CHARACTER(:), ALLOCATABLE :: key
  TYPE(String) :: fedofName
  INTEGER(I4B) :: origin, STAT
  LOGICAL(LGT) :: isfedof, isok, isFound
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isfedof = fedof%IsInitiated()

  IF (isfedof) THEN

#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'fedof is already initiated, nothing to do')

    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif

    RETURN
  END IF

! If fedof is NOT initiated then we will call
! fedof%ImportFromToml. The following code is for that.

#ifdef DEBUG_VER
! First lets check if mesh if given or not
  isok = PRESENT(dom)
  CALL AssertError1(isok, myName, &
                    "Mesh is not given to initiate fedof")
#endif

! Getting geofedofName which is a subtable name in
! toml file that contains data for fedof
  key = "geofedofName"
  CALL GetValue(table=table, key=key, VALUE=fedofName, &
                default_value=default_fedofName, origin=origin, &
                STAT=STAT, isFound=isFound)

! Get the node from toml table [subtable]
  CALL toml_get(table, fedofName%chars(), node, &
                origin=origin, requested=math%no, STAT=STAT)

#ifdef DEBUG_VER
  isok = ASSOCIATED(node)
  CALL AssertError1(isok, myName, &
                    fedofName//" node not found")
#endif

! Now we can init fedof from toml
  CALL fedof%ImportFromToml(table=node, dom=dom)

  node => NULL()
  key = ""
  fedofName = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE AbstractFieldReadGeoFEDOFFromToml1

!----------------------------------------------------------------------------
!                                               AbstractFieldReadFEDOfromToml
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                 AbstractFieldReadGeoFEDOFFromToml@IOMethods
!----------------------------------------------------------------------------

!   This method is used by ReadFromToml methods
! If fedof is not initiated then it will be initiated by
!   calling fedof%ImportFromToml(node) method.
! In this case we will initiate different fedof for each physical
! variables

SUBROUTINE AbstractFieldReadGeoFEDOFFromToml2(table, fedof, dom)
  TYPE(toml_table), INTENT(INOUT) :: table
  TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:)
    !! The size of fedof should be total number of physical variables
    !! If fedof is allocated then all its ptr should be associated
    !! Read docs of AbstractFieldReadFEDOFFromToml1
  CLASS(AbstractDomain_), OPTIONAL, TARGET, INTENT(IN) :: dom
    !! Read docs of AbstractFieldReadFEDOFFromToml1

! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadGeoFEDOFFromToml2()"
#endif

  CHARACTER(:), ALLOCATABLE :: key
  TYPE(String), ALLOCATABLE :: physicalVarNames(:)
  INTEGER(I4B) :: origin, STAT, tsize, ii, tPhysicalVarNames
  LOGICAL(LGT) :: isok, isfedofalloc, isPhysicalVarNames, &
                  isPhysicalVarNamesScalar, isfedof
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  key = "physicalVarNames"

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading '//key//' ...')
#endif

  CALL GetValue(table=table, key=key, VALUE=physicalVarNames, &
                origin=origin, STAT=STAT, &
                isFound=isPhysicalVarNames, isScalar=isPhysicalVarNamesScalar)
  tPhysicalVarNames = 0
  IF (isPhysicalVarNames) tPhysicalVarNames = SIZE(physicalVarNames)

  isfedofalloc = ALLOCATED(fedof)
  IF (isfedofalloc) THEN
    tsize = SIZE(fedof)

#ifdef DEBUG_VER
    isok = tsize .EQ. tPhysicalVarNames
    CALL AssertError1(isok, myName, &
                      "fedof size does not match physicalVarNames size")

    DO ii = 1, tPhysicalVarNames
      isok = ASSOCIATED(fedof(ii)%ptr)
      CALL AssertError1(isok, myName, &
                        "fedof("//ToString(ii)//")%ptr is not associated")
    END DO
#endif

  ELSE
    tsize = tPhysicalVarNames
    ALLOCATE (fedof(tsize))

    DO ii = 1, tPhysicalVarNames
      ALLOCATE (FEDOF_ :: fedof(ii)%ptr)
    END DO
  END IF

  nameloop: DO ii = 1, tPhysicalVarNames
    isfedof = fedof(ii)%ptr%IsInitiated()
    IF (isfedof) CYCLE nameloop

    ! Get the node (subtable) from toml table for each physical variable
    CALL toml_get(table, physicalVarNames(ii)%chars(), node, &
                  origin=origin, requested=math%no, STAT=STAT)

#ifdef DEBUG_VER
    isok = ASSOCIATED(node)
    CALL AssertError1(isok, myName, &
                      physicalVarNames(ii)//" node not found")
#endif

    ! Now we can init fedof from toml
    CALL AbstractFieldReadGeoFEDOFFromToml1(table=node, fedof=fedof(ii)%ptr, &
                                            dom=dom)

  END DO nameloop

  key = ""
  DO ii = 1, tPhysicalVarNames
    physicalVarNames(ii) = ""
  END DO
  DEALLOCATE (physicalVarNames)
  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE AbstractFieldReadGeoFEDOFFromToml2

!----------------------------------------------------------------------------
!                                         AbstractFieldReadGeoFEDOFFromToml
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                 AbstractFieldReadGeoFEDOFFromToml@IOMethods
!----------------------------------------------------------------------------

! This method is used by ReadFromToml methods
! If fedof is not initiated then it will be initiated by
!   calling fedof%ImportFromToml(node) method.
! In this case we will initiate different fedof for each physical
! variables

SUBROUTINE AbstractFieldReadGeoFEDOFFromToml3(table, fedof, dom)
  TYPE(toml_table), INTENT(INOUT) :: table
  TYPE(FEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: fedof(:)
    !! The size of fedof should be total number of physical variables
    !! Read docs of AbstractFieldReadFEDOFFromToml1
  TYPE(AbstractDomainPointer_), INTENT(IN) :: dom(:)
    !! Read docs of AbstractFieldReadFEDOFFromToml1

! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadGeoFEDOFFromToml3()"
#endif

  CHARACTER(:), ALLOCATABLE :: key
  TYPE(String), ALLOCATABLE :: physicalVarNames(:)
  INTEGER(I4B) :: origin, STAT, tsize, ii, tPhysicalVarNames, tmesh
  LOGICAL(LGT) :: isok, isfedofalloc, isPhysicalVarNames, &
                  isPhysicalVarNamesScalar, isfedof
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  key = "physicalVarNames"

#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Reading '//key//' ...')
#endif

  CALL GetValue(table=table, key=key, VALUE=physicalVarNames, &
                origin=origin, STAT=STAT, &
                isFound=isPhysicalVarNames, isScalar=isPhysicalVarNamesScalar)
  tPhysicalVarNames = 0
  IF (isPhysicalVarNames) tPhysicalVarNames = SIZE(physicalVarNames)

  isfedofalloc = ALLOCATED(fedof)
  IF (isfedofalloc) THEN
    tsize = SIZE(fedof)

#ifdef DEBUG_VER
    isok = tsize .EQ. tPhysicalVarNames
    CALL AssertError1(isok, myName, &
                      "fedof size does not match physicalVarNames size")

    DO ii = 1, tsize
      isok = ASSOCIATED(fedof(ii)%ptr)
      CALL AssertError1(isok, myName, &
                        "fedof("//ToString(ii)//")%ptr is not associated")
    END DO
#endif

  ELSE
    tsize = tPhysicalVarNames
    ALLOCATE (fedof(tsize))

    DO ii = 1, tsize
      ALLOCATE (FEDOF_ :: fedof(ii)%ptr)
    END DO
  END IF

#ifdef DEBUG_VER
  tmesh = SIZE(dom)
  isok = tmesh .EQ. tsize
  CALL AssertError1(isok, myName, &
                    "mesh size does not match physicalVarNames size")

  DO ii = 1, tsize
    isok = ASSOCIATED(dom(ii)%ptr)
    CALL AssertError1(isok, myName, &
                      "mesh("//ToString(ii)//")%ptr is not associated")
  END DO
#endif

  nameloop: DO ii = 1, tPhysicalVarNames
    isfedof = fedof(ii)%ptr%IsInitiated()
    IF (isfedof) CYCLE nameloop

    ! Get the node (subtable) from toml table for each physical variable
    CALL toml_get(table, physicalVarNames(ii)%chars(), node, &
                  origin=origin, requested=math%no, STAT=STAT)

#ifdef DEBUG_VER
    isok = ASSOCIATED(node)
    CALL AssertError1(isok, myName, &
                      physicalVarNames(ii)//" node not found")
#endif

    ! Now we can init fedof from toml
    CALL AbstractFieldReadGeoFEDOFFromToml1(table=node, fedof=fedof(ii)%ptr, &
                                            dom=dom(ii)%ptr)

  END DO nameloop

  key = ""
  DO ii = 1, tPhysicalVarNames
    physicalVarNames(ii) = ""
  END DO
  DEALLOCATE (physicalVarNames)

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE AbstractFieldReadGeoFEDOFFromToml3

!----------------------------------------------------------------------------
!                                         AbstractFieldReadTimeFEDOFFromToml1
!----------------------------------------------------------------------------

!   This method is used by ReadFromToml methods
! - If timefedof is not present then this method does nothing
! - If timefedof is present and it is initiated then it will do nothing
! - If timefedof is present and it is not initiated then it will be initiated
! by calling timefedof%ImportFromToml(node) method.

SUBROUTINE AbstractFieldReadTimeFEDOFFromToml1(table, timefedof)
  TYPE(toml_table), INTENT(INOUT) :: table
  CLASS(TimeFEDOF_), OPTIONAL, TARGET, INTENT(INOUT) :: timefedof
    !! Timefedof, read the docs above

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadTimeFEDOFFromToml1()"
#endif
  CHARACTER(*), PARAMETER :: DEFAULT_FEDOFNAME = "timefedof"
  CHARACTER(*), PARAMETER :: DEFAULT_FEDOFNAME_KEY = "timefedofName"
  CHARACTER(:), ALLOCATABLE :: key
  TYPE(String) :: fedofName
  INTEGER(I4B) :: origin, STAT
  LOGICAL(LGT) :: isfedof, isok, isFound
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isok = PRESENT(timefedof)
  IF (.NOT. isok) THEN

#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'timefedof is not present, nothing to do')

    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif

    RETURN

  END IF

  isfedof = timefedof%IsInitiated()

  IF (isfedof) THEN

#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'fedof is already initiated, nothing to do')

    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif

    RETURN
  END IF

! If timefedof is NOT initiated then we will call
! timefedof%ImportFromToml. The following code is for that.

! Getting fedofName which is a subtable name in
! toml file that contains data for fedof
  key = DEFAULT_FEDOFNAME_KEY
  CALL GetValue(table=table, key=key, VALUE=fedofName, &
                default_value=DEFAULT_FEDOFNAME, origin=origin, &
                STAT=STAT, isFound=isFound)

! Get the node from toml table [subtable]
  CALL toml_get(table, fedofName%chars(), node, &
                origin=origin, requested=math%no, STAT=STAT)

#ifdef DEBUG_VER
  isok = ASSOCIATED(node)
  CALL AssertError1(isok, myName, &
                    fedofName//" node not found")
#endif

! Now we can init fedof from toml
  CALL timefedof%ImportFromToml(table=node)

  node => NULL()
  key = ""
  fedofName = ""

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE AbstractFieldReadTimeFEDOFFromToml1

!----------------------------------------------------------------------------
!                               AbstractFieldReadTimeFEDOFFromToml@IOMethods
!----------------------------------------------------------------------------

!   This method is used by ReadFromToml methods
! - If timefedof is not present then this method does nothing
! - If timefedof is present and it is initiated then it will do nothing
! - If timefedof is present and it is not initiated then it will be initiated
!   by calling timefedof%ImportFromToml(node) method.

SUBROUTINE AbstractFieldReadTimeFEDOFFromToml2(table, timefedof)
  TYPE(toml_table), INTENT(INOUT) :: table
  TYPE(TimeFEDOFPointer_), ALLOCATABLE, INTENT(INOUT) :: timefedof(:)
  !! The size of timefedof should be total number of physical variables
  !! If timefedof is allocated then all its ptr should be associated

  ! Internal variables
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadTimeFEDOFFromToml2()"
#endif

  TYPE(String), ALLOCATABLE :: physicalVarNames(:)
  INTEGER(I4B) :: origin, STAT, ii, tsize
  LOGICAL(LGT) :: isok, isFound, isScalar
  TYPE(toml_table), POINTER :: node

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  CALL GetValue(table=table, key="physicalVarNames", &
                VALUE=physicalVarNames, origin=origin, STAT=STAT, &
                isFound=isFound, isScalar=isScalar)
  tsize = 0
  IF (isFound) tsize = SIZE(physicalVarNames)

  isok = ALLOCATED(timefedof)
  IF (.NOT. isok) THEN
    ALLOCATE (timefedof(tsize))
    DO ii = 1, tsize
      ALLOCATE (timefedof(ii)%ptr)
    END DO
  END IF

#ifdef DEBUG_VER
  CALL AssertError2(SIZE(timefedof), tsize, myName, &
                    "a=size(timefedof), b=size(physicalVarNames)")
#endif

  nameloop: DO ii = 1, tsize

#ifdef DEBUG_VER
    isok = ASSOCIATED(timefedof(ii)%ptr)
    CALL AssertError1(isok, myName, &
                      "timefedof("//ToString(ii)//")%ptr is not associated")
#endif

    isok = timefedof(ii)%ptr%IsInitiated()
    IF (isok) CYCLE nameloop

    ! Get the node (subtable) from toml table for each physical variable
    node => NULL()
    CALL toml_get(table, physicalVarNames(ii)%chars(), node, &
                  origin=origin, requested=math%no, STAT=STAT)

#ifdef DEBUG_VER
    isok = ASSOCIATED(node)
    CALL AssertError1(isok, myName, &
                      physicalVarNames(ii)//" node not found")
#endif

    CALL AbstractFieldReadTimeFEDOFFromToml1(table=node, &
                                             timefedof=timefedof(ii)%ptr)
  END DO nameloop

  node => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE AbstractFieldReadTimeFEDOFFromToml2

!----------------------------------------------------------------------------
!                                                AbstractFieldReadDBCFromToml
!----------------------------------------------------------------------------

SUBROUTINE AbstractFieldReadDBCFromToml(obj, table)
  CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadDBCFromToml()"
#endif

  LOGICAL(LGT) :: isok
  CLASS(AbstractDomain_), POINTER :: dom

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dom => NULL()
  isok = ASSOCIATED(obj%fedof)
  IF (isok) THEN
    dom => obj%fedof%GetDomainPointer()
  END IF

#ifdef DEBUG_VER
  isok = ALLOCATED(obj%fedofs)
  IF (isok) THEN
    CALL AssertError1(math%no, myName, &
                      'Currently, this routine cannot be used '// &
                      "with multiple domains")
  END IF
#endif

  CALL DirichletBCImportFromToml(obj=obj%dbc, tomlName="dirichletBC", &
                                 table=table, dom=dom)
  dom => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif

END SUBROUTINE AbstractFieldReadDBCFromToml

!----------------------------------------------------------------------------
!                                                AbstractFieldReadNBCFromToml
!----------------------------------------------------------------------------

!----------------------------------------------------------------------------
!                                     AbstractFieldReadNBCFromToml@IOMethods
!----------------------------------------------------------------------------

SUBROUTINE AbstractFieldReadNBCFromToml(obj, table)
  CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadNBCFromToml()"
#endif

  LOGICAL(LGT) :: isok
  CLASS(AbstractDomain_), POINTER :: dom

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dom => NULL()
  isok = ASSOCIATED(obj%fedof)
  IF (isok) THEN
    dom => obj%fedof%GetDomainPointer()
  END IF

#ifdef DEBUG_VER
  isok = ALLOCATED(obj%fedofs)
  IF (isok) THEN
    CALL AssertError1(math%no, myName, &
                      'Currently, this routine cannot be used '// &
                      "with multiple domains")
  END IF
#endif

  CALL NeumannBCImportFromToml(obj=obj%nbc, tomlName="neumannBC", &
                               table=table, dom=dom)
  dom => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE AbstractFieldReadNBCFromToml

!----------------------------------------------------------------------------
!                                          AbstractFieldReadPointNBCFromToml
!----------------------------------------------------------------------------

SUBROUTINE AbstractFieldReadPointNBCFromToml(obj, table)
  CLASS(AbstractNodeField_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "AbstractFieldReadPointNBCFromToml()"
#endif

  LOGICAL(LGT) :: isok
  CLASS(AbstractDomain_), POINTER :: dom

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  dom => NULL()
  isok = ASSOCIATED(obj%fedof)
  IF (isok) THEN
    dom => obj%fedof%GetDomainPointer()
  END IF

#ifdef DEBUG_VER
  isok = ALLOCATED(obj%fedofs)
  IF (isok) THEN
    CALL AssertError1(math%no, myName, &
                      "Currently, this routine cannot be "// &
                      "used with multiple domains")
  END IF
#endif

  CALL NeumannBCImportFromToml(obj=obj%nbc_point, tomlName="pointNeumannBC", &
                               table=table, dom=dom)
  dom => NULL()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE AbstractFieldReadPointNBCFromToml

!----------------------------------------------------------------------------
!                                                AbstractFieldBCListIsEmpty
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
! True when dbc, nbc and nbc_point have no associated entry
! (used only in debug mode)
FUNCTION AbstractFieldBCListIsEmpty(obj) RESULT(ans)
  CLASS(AbstractNodeField_), INTENT(IN) :: obj
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii

  ans = math%yes

  IF (ALLOCATED(obj%dbc)) THEN
    DO ii = 1, SIZE(obj%dbc)
      IF (ASSOCIATED(obj%dbc(ii)%ptr)) ans = math%no
    END DO
  END IF

  IF (ALLOCATED(obj%nbc)) THEN
    DO ii = 1, SIZE(obj%nbc)
      IF (ASSOCIATED(obj%nbc(ii)%ptr)) ans = math%no
    END DO
  END IF

  IF (ALLOCATED(obj%nbc_point)) THEN
    DO ii = 1, SIZE(obj%nbc_point)
      IF (ASSOCIATED(obj%nbc_point(ii)%ptr)) ans = math%no
    END DO
  END IF
END FUNCTION AbstractFieldBCListIsEmpty
#endif

!----------------------------------------------------------------------------
!                                                                    Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE TomlMethods
