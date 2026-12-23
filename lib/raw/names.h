/* What these files have in common is called burrow_… in the program, for it can have functions with such names of its own. */

#ifndef BURROW_NAMES_H
#define BURROW_NAMES_H

/* area.h */
#define area_at burrow_area_at
#define area_has burrow_area_has
#define place_in burrow_place_in
/* apart.h */
#define centre_of burrow_centre_of
#define distance_to burrow_distance_to
#define distance_to_middle burrow_distance_to_middle
#define farthest_in burrow_farthest_in
#define nearest_in burrow_nearest_in
#define nearest_outside burrow_nearest_outside
#define own_cell burrow_own_cell
/* asked.h */
#define begin_copy burrow_begin_copy
#define copy_ranges burrow_copy_ranges
#define copy_values burrow_copy_values
#define count_ranges burrow_count_ranges
#define count_values burrow_count_values
#define fits burrow_fits
#define let_go burrow_let_go
#define size_of burrow_size_of
/* column.h */
#define column_add burrow_column_add
#define column_at burrow_column_at
#define column_begin burrow_column_begin
#define column_next burrow_column_next
#define column_open burrow_column_open
#define column_same burrow_column_same
/* compare.h */
#define compare burrow_compare
#define compare_long_double burrow_compare_long_double
#define raw_rank burrow_raw_rank
#define value_rank burrow_value_rank
/* filter.h, place.h */
#define passes burrow_passes
#define point_of burrow_point_of
/* key.h */
#define behind burrow_behind
#define encode burrow_encode
#define encode_for_sort burrow_encode_for_sort
#define values_at burrow_values_at
/* scan.h */
#define batch_of burrow_batch_of
#define check burrow_check
#define item_of burrow_item_of
#define raw_list burrow_raw_list

#endif
