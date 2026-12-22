# This program is a part of EASIFEM library
# Copyright (C) 2020-2021  Vikas Sharma, Ph.D
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https: //www.gnu.org/licenses/>
#

# The BIND(C) interfaces in src/GmshInterface follow the C API of gmsh 5.
# The C API has no optional arguments: with another major version the
# library compiles and links, but the calls corrupt memory at run time.
# Therefore configure stops for another major version (#1934).
if(USE_GMSH_SDK)
    set(EASIFEM_GMSH_API_VERSION_MAJOR 5)
    set(_gmsh_hints "")
    if(GMSH_LIBRARIES)
        get_filename_component(_gmsh_libdir "${GMSH_LIBRARIES}" DIRECTORY)
        list(APPEND _gmsh_hints "${_gmsh_libdir}/../include")
    endif()
    find_path(
        GMSH_INCLUDE_DIR
        NAMES gmshc.h
        HINTS ${_gmsh_hints}
        DOC "Directory with gmshc.h of the gmsh SDK"
    )
    if(NOT GMSH_INCLUDE_DIR)
        message(
            FATAL_ERROR
            "[GmshAPI] :: gmshc.h of the gmsh SDK not found. "
            "Set GMSH_INCLUDE_DIR, or configure with -D USE_GMSH_SDK=OFF."
        )
    endif()
    file(
        STRINGS "${GMSH_INCLUDE_DIR}/gmshc.h"
        _gmsh_version_line
        REGEX "^#define GMSH_API_VERSION \"[0-9.]+\""
    )
    string(
        REGEX MATCH
        "[0-9]+\\.[0-9]+\\.[0-9]+"
        GMSH_API_VERSION
        "${_gmsh_version_line}"
    )
    string(REGEX MATCH "^[0-9]+" GMSH_API_VERSION_MAJOR "${GMSH_API_VERSION}")
    if(NOT GMSH_API_VERSION_MAJOR EQUAL EASIFEM_GMSH_API_VERSION_MAJOR)
        message(
            FATAL_ERROR
            "[GmshAPI] :: easifemClasses needs the gmsh "
            "${EASIFEM_GMSH_API_VERSION_MAJOR} SDK, but "
            "${GMSH_INCLUDE_DIR}/gmshc.h is gmsh '${GMSH_API_VERSION}'. "
            "Install the gmsh ${EASIFEM_GMSH_API_VERSION_MAJOR} SDK "
            "(https://gmsh.info) and build easifemBase with it, or "
            "configure with -D USE_GMSH_SDK=OFF."
        )
    endif()
    message(
        STATUS
        "[INFO] :: gmsh API ${GMSH_API_VERSION}: ${GMSH_INCLUDE_DIR}/gmshc.h"
    )
endif()

if(USE_GMSH_SDK)
    set(src_path "${CMAKE_CURRENT_LIST_DIR}/src/")
    target_sources(
        ${PROJECT_NAME}
        PRIVATE
            ${src_path}/GmshInterface/GmshInterface.F90
            ${src_path}/GmshInterface/GmshBasicInterface.F90
            ${src_path}/GmshInterface/GmshOptionInterface.F90
            ${src_path}/GmshInterface/GmshGraphicsInterface.F90
            ${src_path}/GmshInterface/GmshFLTKInterface.F90
            ${src_path}/GmshInterface/GmshOnelabInterface.F90
            ${src_path}/GmshInterface/GmshModelInterface.F90
            ${src_path}/GmshInterface/GmshModelGeoInterface.F90
            ${src_path}/GmshInterface/GmshModelGeoMeshInterface.F90
            ${src_path}/GmshInterface/GmshModelOccInterface.F90
            ${src_path}/GmshInterface/GmshModelOccMeshInterface.F90
            ${src_path}/GmshInterface/GmshModelMeshInterface.F90
    )
endif()

if(USE_GMSH_SDK)
    set(src_path "${CMAKE_CURRENT_LIST_DIR}/src/")
    target_sources(
        ${PROJECT_NAME}
        PRIVATE
            ${src_path}/GmshFLTK_Class.F90
            ${src_path}/GmshGraphics_Class.F90
            ${src_path}/GmshModel_Class.F90
            ${src_path}/GmshModelGeo_Class.F90
            ${src_path}/GmshModelGeoMesh_Class.F90
            ${src_path}/GmshModelMesh_Class.F90
            ${src_path}/GmshModelOcc_Class.F90
            ${src_path}/GmshModelOccMesh_Class.F90
            ${src_path}/GmshOnelab_Class.F90
            ${src_path}/GmshOption_Class.F90
            ${src_path}/Gmsh_Class.F90
    )
else()
    set(src_path "${CMAKE_CURRENT_LIST_DIR}/src/")
    target_sources(${PROJECT_NAME} PRIVATE ${src_path}/NoGmsh/Gmsh_Class.F90)
endif()
