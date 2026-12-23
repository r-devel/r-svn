/*
 *  R : A Computer Language for Statistical Data Analysis
 *  Copyright (C) 1998, 1999  Guido Masarotto and Brian Ripley
 *  Copyright (C) 2004        The R Foundation
 *
 *  This program is free software; you can redistribute it and/or modify
 *  it under the terms of the GNU General Public License as published by
 *  the Free Software Foundation; either version 2 of the License, or
 *  (at your option) any later version.
 *
 *  This program is distributed in the hope that it will be useful,
 *  but WITHOUT ANY WARRANTY; without even the implied warranty of
 *  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 *  GNU General Public License for more details.
 *
 *  You should have received a copy of the GNU General Public License
 *  along with this program; if not, a copy is available at
 *  https://www.R-project.org/Licenses/
 */

#define RW_MDI         0x0001
#define RW_TOOLBAR     0x0010
#define RW_STATUSBAR   0x0100
#define RW_LARGEICONS   0x1000

#define CASCADE 1
#define TILEHORIZ 2
#define TILEVERT 3
#define MINIMIZE 4
#define RESTORE 5

extern int MDIset;

#include <R_ext/Boolean.h>
#include <R_ext/libextern.h>
LibExtern int RguiMDI;
LibExtern window RConsole;
LibExtern window RFrame;
LibExtern int Rwin_graphicsx, Rwin_graphicsy;
LibExtern Rboolean AllDevicesKilled;
#undef LibExtern

typedef struct {
    menuitem m;
    char *name;
    char *action;
}  uitem;
typedef uitem *Uitem;

typedef struct {
    int numItems;
    Uitem *mItems;
} menuItems;

struct structHelpMenuItems {
    menuitem mhelp, mmanintro, mmanref, mmandata,
	mmanext, mmanint, mmanlang, mmanadmin, mmanSweave,
	mman0, mapropos, mhelpstart, 
	mhelpsearch, msearchRsite, mFAQ, mrwFAQ, mCRAN;
    menu mman;
};
typedef struct structHelpMenuItems *HelpMenuItems;

struct structPkgMenuItems {
    menuitem mpkgl, mpkgm, mpkgi, mpkgil, mpkgu, mrepos;
};
typedef struct structPkgMenuItems *PkgMenuItems;

#include <R_ext/Error.h> /* for R_ShowMessage */
#include <R_ext/Visibility.h>
int check_doc_file(const char *);
void internal_shellexec(const char *);

R_DLL_EXPORT int winaddmenu(const char * name, char *errmsg);
R_DLL_EXPORT int winaddmenuitem(const char * item, const char * menu, const char * action, char *errmsg);
R_DLL_EXPORT int windelmenu(const char * menu, char *errmsg); /* delete one menu and its items and submenus */
R_DLL_EXPORT void windelmenus(const char * prefix); /* delete all menus which start with a certain prefix */
R_DLL_EXPORT int windelmenuitem(const char * item,const  char * menu, char *errmsg);

R_DLL_EXPORT int numwinmenus(void);
R_DLL_EXPORT char *getusermenuname(int pos);
R_DLL_EXPORT menuItems *wingetmenuitems(const char *mname, char *errmsg);
R_DLL_EXPORT void freemenuitems(menuItems *items);

R_DLL_EXPORT void Rwin_fpset(void);

void Rgui_configure(void);
R_DLL_EXPORT void readconsolecfg(void);
void breaktodebugger(void);

#define USE_MDI 1

#ifdef USE_MDI
R_DLL_EXPORT int RgetMDIwidth(void);
R_DLL_EXPORT int RgetMDIheight(void);
#endif

void menuconfig(control m);
void menuclear(control m);
int RguiPackageMenu(PkgMenuItems pmenu);
void pkgmenuact(PkgMenuItems pmenu);
int RguiCommonHelp(menu m, HelpMenuItems hmenu);
void helpmenuact(HelpMenuItems hmenu);
R_DLL_EXPORT void showstatusbar(void);

menu getGraphMenu(const char *); /* from extra.c */
