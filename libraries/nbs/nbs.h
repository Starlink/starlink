#ifndef NBS_H
#define NBS_H
int nbc_tune(char*, int, int*, int*);
int nbc_tune_noticeboard(item_id, char*, int, int*, int*);
int nbc_begin_definition(item_id*, int*);
int nbc_define_structure(item_id, char*, char*, item_id*, int*);
int nbc_define_primitive(item_id, char*, char*, int, int, item_id*, int*);
int nbc_define_shape(item_id, int, int[], int*);
int nbc_end_definition(char*, char*, int*);
int nbc_restore_definition(char*, char*, int*);
int nbc_restore_noticeboard(char*, char*, int*);
int nbc_save_noticeboard(item_id, int*);
int nbc_find_noticeboard(char*, item_id*, int*);
int nbc_find_item(item_id, char*, item_id*, int*);
int nbc_find_nth_item(item_id, int, item_id*, int*);
int nbc_lose_noticeboard(item_id, char*, int*);
int nbc_lose_item(item_id, char*, int*);
int nbc_put_value(item_id, int, int, char[], int*);
int nbc_put_cvalue(item_id, int, char*, int*);
int nbc_put_shape(item_id, int, int[], int*);
int nbc_inc_modified(item_id, int*);
int nbc_put_size(item_id, int, int*);
int nbc_put_trigger(item_id, int(*)(item_id, int*), int*);
int nbc_get_cvalue(item_id, int, char*, int*, int*);
int nbc_get_value(item_id, int, int, char[], int*, int*);
int nbc_get_shape(item_id, int*, int[], int*, int*);
int nbc_get_modified(item_id, int*, int*);
int nbc_get_modified_pointer(item_id, data_id*, int*);
int nbc_get_updated(item_id, int*, int*);
int nbc_get_pointer(item_id, data_id*, int*);
int nbc_get_name(item_id, char*, int*);
int nbc_get_type(item_id, char*, int*);
int nbc_get_size(item_id, int*, int*, int*);
int nbc_get_primitive(item_id, int*, int*);
int nbc_get_parent(item_id, item_id*, int*);
int nbc_get_children(item_id, int*, int*);
int nbc_get_info(item_id, char*, int*, int*);
int nbc_get_cinfo(item_id, char*, char*, int*);
#endif
