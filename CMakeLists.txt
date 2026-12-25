cmake_minimum_required(VERSION 3.21)
project(vmar_lss_expansion VERSION 0.3.0 LANGUAGES C)
include(CTest)
set(VMAR_LSS_ATX_SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../vMAR.LSS.ADTR.Textual" CACHE PATH "Local H07 repository")
if(NOT TARGET vmar_lss_adtr_textual AND NOT EXISTS "${VMAR_LSS_ATX_SOURCE_DIR}/include/vmar_lss_adtr_textual/adtr_textual.h")
 message(FATAL_ERROR "Set VMAR_LSS_ATX_SOURCE_DIR to the local H07 repository")
endif()
function(add_atx)
 set(BUILD_TESTING OFF)
 add_subdirectory("${VMAR_LSS_ATX_SOURCE_DIR}" "${CMAKE_CURRENT_BINARY_DIR}/atx_dependency" EXCLUDE_FROM_ALL)
endfunction()
if(NOT TARGET vmar_lss_adtr_textual)
 add_atx()
endif()
add_library(vmar_lss_expansion src/expansion.c src/curacion.c src/experimento_h24.c)
set_target_properties(vmar_lss_expansion PROPERTIES C_STANDARD 23 C_STANDARD_REQUIRED YES C_EXTENSIONS NO)
target_include_directories(vmar_lss_expansion PUBLIC "${CMAKE_CURRENT_SOURCE_DIR}/include")
target_link_libraries(vmar_lss_expansion PUBLIC vmar_lss_adtr_textual)
if(UNIX AND NOT APPLE)
 target_link_libraries(vmar_lss_expansion PUBLIC m)
endif()
add_executable(lss_exp_cli examples/cli.c)
target_link_libraries(lss_exp_cli PRIVATE vmar_lss_expansion)
if(BUILD_TESTING)
 set(VMAR_LSS_ES_SOURCE_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../vMAR.LSS.ES" CACHE PATH "Local ES repository")
 add_executable(lss_exp_test tests/test_expansion.c)
 target_link_libraries(lss_exp_test PRIVATE vmar_lss_expansion)
 add_test(NAME expansion_contracts COMMAND lss_exp_test "${VMAR_LSS_ES_SOURCE_DIR}/resources/es")
 find_package(Python3 COMPONENTS Interpreter QUIET)
 if(Python3_Interpreter_FOUND)
  add_test(NAME expansion_cli COMMAND ${Python3_EXECUTABLE} "${CMAKE_CURRENT_SOURCE_DIR}/tests/cli_test.py" $<TARGET_FILE:lss_exp_cli> "${VMAR_LSS_ES_SOURCE_DIR}/resources/es")
 endif()
endif()

option(LSS_H17_MODELS "Build H17 relational learning with official vMAR providers" OFF)
if(LSS_H17_MODELS)
 set(VMAR_PREFIX "" CACHE PATH "Installation prefix of pinned vMAR providers")
 foreach(pair IN ITEMS "proto|vmar_prototypes/prototypes.h|vmar_prototypes" "mlp|vmar_mlp/mlp.h|vmar_mlp" "core|vmar/neuron.h|vmar_core")
  string(REPLACE "|" ";" parts "${pair}")
  list(GET parts 0 key)
  list(GET parts 1 header)
  list(GET parts 2 lib)
  find_path(${key}_inc NAMES "${header}" PATHS "${VMAR_PREFIX}/include" NO_DEFAULT_PATH REQUIRED)
  find_library(${key}_lib NAMES "${lib}" PATHS "${VMAR_PREFIX}/lib" "${VMAR_PREFIX}/lib64" NO_DEFAULT_PATH REQUIRED)
 endforeach()
 target_sources(vmar_lss_expansion PRIVATE src/relevancia.c)
 target_include_directories(vmar_lss_expansion PRIVATE ${proto_inc} ${mlp_inc} ${core_inc})
 target_link_libraries(vmar_lss_expansion PUBLIC ${proto_lib} ${mlp_lib} ${core_lib})
 add_executable(lss_h17_eval examples/h17_eval.c)
 target_link_libraries(lss_h17_eval PRIVATE vmar_lss_expansion)
 if(BUILD_TESTING)
  add_executable(lss_h17_test tests/test_relevancia.c)
  target_link_libraries(lss_h17_test PRIVATE vmar_lss_expansion)
  add_test(NAME h17_relevance COMMAND lss_h17_test)
  add_executable(lss_h17_pipeline tests/test_h17_pipeline.c)
  target_link_libraries(lss_h17_pipeline PRIVATE vmar_lss_expansion)
  add_test(NAME h17_expansion_pipeline COMMAND lss_h17_pipeline "${VMAR_LSS_ES_SOURCE_DIR}/resources/es")
 endif()
endif()

# H24-R1: protocolo y metricas
if(BUILD_TESTING)
 add_executable(lss_h24_protocol_test
  tests/test_h24_protocol.c)
 target_link_libraries(lss_h24_protocol_test
  PRIVATE vmar_lss_expansion)
 add_test(NAME h24_protocol
  COMMAND lss_h24_protocol_test)
endif()

# H24-R2: proveedor nativo Prototypes
option(LSS_H24_PROTO "Enable H24 prototype classifier" OFF)

if(LSS_H24_PROTO)
 find_package(vmar_prototypes 0.3.2 CONFIG REQUIRED)
 target_sources(vmar_lss_expansion PRIVATE src/prototipos_h24.c)
 target_link_libraries(vmar_lss_expansion PUBLIC vmar_prototypes::prototypes)

 if(BUILD_TESTING)
  add_executable(lss_h24_proto_test tests/test_prototipos_h24.c)
  target_link_libraries(lss_h24_proto_test PRIVATE vmar_lss_expansion)
  add_test(NAME h24_prototypes COMMAND lss_h24_proto_test)
 endif()
endif()

# H24-R3: proveedor nativo MLP
option(LSS_H24_MLP "Enable H24 supervised MLP" OFF)

if(LSS_H24_MLP)
 find_package(vMARMLP CONFIG REQUIRED)
 target_sources(vmar_lss_expansion PRIVATE src/mlp_h24.c)
 target_link_libraries(vmar_lss_expansion PUBLIC vmar::mlp)

 if(BUILD_TESTING)
  add_executable(lss_h24_mlp_test tests/test_mlp_h24.c)
  target_link_libraries(lss_h24_mlp_test PRIVATE vmar_lss_expansion)
  add_test(NAME h24_mlp COMMAND lss_h24_mlp_test)
 endif()
endif()

# H24-R4: combinaciones nativas
option(LSS_H24_COMBINAR "Enable H24 combinations" OFF)

if(LSS_H24_COMBINAR)
 if(NOT LSS_H24_PROTO OR NOT LSS_H24_MLP)
  message(FATAL_ERROR
   "H24 combinations require LSS_H24_PROTO and LSS_H24_MLP")
 endif()

 target_sources(vmar_lss_expansion PRIVATE
  src/combinacion_h24.c)

 if(BUILD_TESTING)
  add_executable(lss_h24_comb_test
   tests/test_combinacion_h24.c)
  target_link_libraries(lss_h24_comb_test
   PRIVATE vmar_lss_expansion)
  add_test(NAME h24_combinations
   COMMAND lss_h24_comb_test)
 endif()
endif()

# H24-R5: observacion mediante vMAR.ML
option(LSS_H24_ML "Enable H24 ML observation" OFF)

if(LSS_H24_ML)
 if(NOT LSS_H24_COMBINAR)
  message(FATAL_ERROR "H24 ML requires LSS_H24_COMBINAR")
 endif()

 set(VMAR_ML_PREFIX "" CACHE PATH "Installed vMAR.ML prefix")

 find_path(H24_ML_INCLUDE vmar_ml/evaluation.h
   PATHS "${VMAR_ML_PREFIX}/include"
   NO_DEFAULT_PATH REQUIRED)

 find_library(H24_ML_LIBRARY NAMES vmar_ml
   PATHS "${VMAR_ML_PREFIX}/lib"
         "${VMAR_ML_PREFIX}/lib64"
   NO_DEFAULT_PATH REQUIRED)

 target_sources(vmar_lss_expansion PRIVATE
   src/observacion_h24.c)

 target_include_directories(vmar_lss_expansion PRIVATE
   ${H24_ML_INCLUDE})

 target_link_libraries(vmar_lss_expansion PUBLIC
   ${H24_ML_LIBRARY})

 if(UNIX AND NOT APPLE)
  target_link_libraries(vmar_lss_expansion PUBLIC m)
 endif()

 if(BUILD_TESTING)
  add_executable(lss_h24_obs_test
    tests/test_observacion_h24.c)

  target_link_libraries(lss_h24_obs_test
    PRIVATE vmar_lss_expansion)

  add_test(NAME h24_observation
    COMMAND lss_h24_obs_test)
 endif()
endif()

# H24-R6: banco experimental C0-C5
option(LSS_H24_BANCO "Build H24 experiment runner" OFF)

if(LSS_H24_BANCO)
 if(NOT LSS_H24_ML OR NOT LSS_H24_COMBINAR)
  message(FATAL_ERROR "Banco H24 requiere ML y combinaciones")
 endif()

 add_executable(lss_h24_banco tests/banco_h24.c)
 target_link_libraries(lss_h24_banco PRIVATE vmar_lss_expansion)
endif()

# LSS-H25 additive extension
include("${CMAKE_CURRENT_SOURCE_DIR}/h25/CMakeLists.txt")
