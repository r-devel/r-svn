#ifndef WC_HISTORY_H
#define WC_HISTORY_H

#include <R_ext/Visibility.h>

void wgl_hist_init(int size, int beep);
R_DLL_EXPORT void wgl_histadd(const wchar_t *buf);
wchar_t *wgl_hist_prev(void);
wchar_t *wgl_hist_next(void);
void wgl_savehistory(const char *file, int size);
void wgl_loadhistory(const char *file);
R_DLL_EXPORT void wgl_savehistoryW(const wchar_t *file, int size);
R_DLL_EXPORT void wgl_loadhistoryW(const wchar_t *file);


#endif /* WC_HISTORY_H */
