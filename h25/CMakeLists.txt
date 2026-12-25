# Included by the parent vmar_lss_expansion project.
target_sources(vmar_lss_expansion PRIVATE
  "${CMAKE_CURRENT_LIST_DIR}/src/h25.c"
  "${CMAKE_CURRENT_LIST_DIR}/src/adapter.c")
target_include_directories(vmar_lss_expansion PUBLIC
  "$<BUILD_INTERFACE:${CMAKE_CURRENT_LIST_DIR}/include>")
if(BUILD_TESTING)
 add_executable(lss_h25_test "${CMAKE_CURRENT_LIST_DIR}/tests/test.c")
 target_link_libraries(lss_h25_test PRIVATE vmar_lss_expansion)
 add_test(NAME h25_contracts COMMAND lss_h25_test)
 add_executable(lss_h25_eval "${CMAKE_CURRENT_LIST_DIR}/tests/eval.c")
 target_link_libraries(lss_h25_eval PRIVATE vmar_lss_expansion)
endif()
