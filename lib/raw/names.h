/* What these files have in common is called burrow_… in the program, for it can have functions with such names of its own. */

#ifndef BURROW_NAMES_H
#define BURROW_NAMES_H

/* area.h */
#define area_at burrow_area_at
#define edges_around burrow_edges_around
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
/* collate.h */
#define collate burrow_collate
#define first_letter burrow_first_letter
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
#define cell_of burrow_cell_of
#define geojson_of burrow_geojson_of
#define pair_of burrow_pair_of
#define passes burrow_passes
#define point_of burrow_point_of
/* polygon.h */
#define polygon_has burrow_polygon_has
/* found.h */
#define raw_list burrow_raw_list
/* key.h */
#define behind burrow_behind
#define encode burrow_encode
#define encode_for_sort burrow_encode_for_sort
#define turn_around burrow_turn_around
/* lines.h */
#define sort_lines burrow_sort_lines
/* path.h */
#define value_at burrow_value_at
#define values_at burrow_values_at
#define values_in_part burrow_values_in_part
/* scan.h */
#define batch_of burrow_batch_of

#endif
