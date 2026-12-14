/*
 * save and restore routines
 *
 * @(#)save.c	3.9 (Berkeley) 6/16/81
 *
 * The original saved the game by dumping the process's data segment
 * (from &version up to sbrk(0)) and restored it with brk() + read().
 * That cannot work with a modern loader and malloc, so the state is
 * now written field by field.  Pointers are written as indexes or
 * tags and rebuilt on restore.  The file is still XORed with encstr.
 */

#include "curses.h"
#include <ctype.h>
#include <string.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <signal.h>
#include <time.h>
#include "rogue.h"
#include <errno.h>

typedef struct stat STAT;

extern char version[], encstr[];
void free(), exit();
int unlink(), getpid(), fileno();

void encwrite(char *start, unsigned int size, FILE *outf);
int encread(char *start, unsigned int size, int inf);
void auto_save();
void save_file(FILE *savef);

/*
 * Bump SAVE_FORMAT whenever what is written below changes, so that old
 * save files are refused instead of misread.
 */
#define SAVE_MAGIC	"rogue-3.6 save"
#define SAVE_FORMAT	1

/*
 * String tags: a length >= 0 is followed by that many bytes.
 */
#define STR_NULL	(-1)	/* NULL pointer */
#define STR_MONSTER	(-2)	/* monsters[t_type-'A'].m_stats.s_dmg */

/*
 * t_dest tags: >= 0 is &rooms[n].r_gold
 */
#define DEST_NULL	(-1)
#define DEST_HERO	(-2)

/*
 * Every function that can be a daemon or fuse.  A save file stores
 * the index into this table, so only ever add to the end.
 */
static int (*d_funcs[])() = {
    doctor, swander, stomach, runners, rollwand,
    unconfuse, unsee, sight, nohaste,
};
#define NDFUNCS (sizeof d_funcs / sizeof d_funcs[0])

/*
 * Saved with the game: the stat of the save file when it was written,
 * used on restore to spot copied or edited files.
 */
static struct save_hdr {
    char	h_magic[16];
    int		h_format;
    char	h_version[40];
    dev_t	h_dev;
    ino_t	h_ino;
    time_t	h_ctime;
} hdr;

static FILE *sfp;		/* File being saved or restored */
static char *sep;		/* Position in encstr */
static bool sbad;		/* A read came up short */

int save_game()
{
    register FILE *savef;
    register int c;
    char buf[80];

    /*
     * get file name
     */
    mpos = 0;
    if (file_name[0] != '\0')
    {
	msg("Save file (%s)? ", file_name);
	do
	{
	    c = getchar();
	} while (c != 'n' && c != 'N' && c != 'y' && c != 'Y');
	mpos = 0;
	if (c == 'y' || c == 'Y')
	{
	    msg("File name: %s", file_name);
	    goto gotfile;
	}
    }

    do
    {
	msg("File name: ");
	mpos = 0;
	buf[0] = '\0';
	if (get_str(buf, cw) == QUIT)
	{
	    msg("");
	    return FALSE;
	}
	strcpy(file_name, buf);
gotfile:
	if ((savef = fopen(file_name, "w")) == NULL)
	    msg("%s", strerror(errno));	/* fake perror() */
    } while (savef == NULL);

    save_file(savef);
    return TRUE;
}

/*
 * automatically save a file.  This is used if a HUP signal is
 * recieved
 */
void auto_save()
{
    register FILE *savef;
    register int i;

    for (i = 0; i < NSIG; i++)
	signal(i, SIG_IGN);
    if (file_name[0] != '\0' && (savef = fopen(file_name, "w")) != NULL)
	save_file(savef);
    exit(1);
}

/*
 * Low level I/O.  Everything goes through these so it is XORed with
 * encstr as a continuous stream.
 */

static void
put_bytes(const void *p, size_t n)
{
    const unsigned char *cp = p;

    while (n--)
    {
	putc(*cp++ ^ *sep++, sfp);
	if (*sep == '\0')
	    sep = encstr;
    }
}

static void
get_bytes(void *p, size_t n)
{
    unsigned char *cp = p;
    int c;

    while (n--)
    {
	if ((c = getc(sfp)) == EOF)
	{
	    sbad = TRUE;
	    c = 0;
	}
	*cp++ = c ^ *sep++;
	if (*sep == '\0')
	    sep = encstr;
    }
}

#define PUT(x)	put_bytes(&(x), sizeof (x))
#define GET(x)	get_bytes(&(x), sizeof (x))

static void
put_int(int i)
{
    PUT(i);
}

static int
get_int()
{
    int i = 0;

    GET(i);
    return i;
}

static void
put_string(const char *s)
{
    int len;

    if (s == NULL)
	put_int(STR_NULL);
    else
    {
	len = strlen(s);
	put_int(len);
	put_bytes(s, len);
    }
}

/*
 * Read a string written by put_string().  It is malloc'd; a negative tag
 * is returned through *tag (if given) and NULL is returned.
 */
static char *
get_string(int *tag)
{
    int len;
    char *s;

    len = get_int();
    if (tag != NULL)
	*tag = len;
    if (len < 0 || sbad)
	return NULL;
    if (len > 1024)
    {
	sbad = TRUE;
	return NULL;
    }
    s = malloc(len + 1);
    get_bytes(s, len);
    s[len] = '\0';
    return s;
}

/*
 * Arrays of names and guesses
 */
static void
put_strs(char **sp, int n)
{
    while (n--)
	put_string(*sp++);
}

static void
get_strs(char **sp, int n)
{
    while (n--)
	*sp++ = get_string(NULL);
}

static void
put_probs(struct magic_item *mi, int n)
{
    while (n--)
	PUT((mi++)->mi_prob);
}

static void
get_probs(struct magic_item *mi, int n)
{
    while (n--)
	GET((mi++)->mi_prob);
}

/*
 * Objects and lists of them
 */

static void
put_object(struct object *obj)
{
    struct object o = *obj;

    o.o_text = o.o_damage = o.o_hurldmg = NULL;	/* written below */
    PUT(o);
    put_string(obj->o_text);
    put_string(obj->o_damage);
    put_string(obj->o_hurldmg);
}

static void
get_object(struct object *obj)
{
    GET(*obj);
    obj->o_text = get_string(NULL);
    obj->o_damage = get_string(NULL);
    obj->o_hurldmg = get_string(NULL);
}

static int
list_len(struct linked_list *l)
{
    int n;

    for (n = 0; l != NULL; l = next(l))
	n++;
    return n;
}

/*
 * Lists are written head first and rebuilt in the same order.
 */
static void
put_obj_list(struct linked_list *l)
{
    put_int(list_len(l));
    for (; l != NULL; l = next(l))
	put_object((struct object *) ldata(l));
}

static struct linked_list *
get_obj_list()
{
    struct linked_list *head = NULL, *tail = NULL, *item;
    int n;

    n = get_int();
    if (n < 0 || n > 1000)
    {
	sbad = TRUE;
	return NULL;
    }
    while (n-- && !sbad)
    {
	item = new_item(sizeof (struct object));
	get_object((struct object *) ldata(item));
	if (tail == NULL)
	    head = item;
	else
	{
	    tail->l_next = item;
	    item->l_prev = tail;
	}
	tail = item;
    }
    return head;
}

/*
 * Index of an object in a list, or -1
 */
static int
obj_index(struct linked_list *l, struct object *obj)
{
    int i;

    if (obj == NULL)
	return -1;
    for (i = 0; l != NULL; l = next(l), i++)
	if ((struct object *) ldata(l) == obj)
	    return i;
    return -1;
}

static struct object *
index_obj(struct linked_list *l, int i)
{
    if (i < 0)
	return NULL;
    while (l != NULL && i--)
	l = next(l);
    return l == NULL ? NULL : (struct object *) ldata(l);
}

/*
 * Monsters and the player
 */

static void
put_stats(struct stats *st, int type)
{
    struct stats s = *st;

    s.s_dmg = NULL;				/* written below */
    PUT(s);
    if (isupper(type) && st->s_dmg == monsters[type-'A'].m_stats.s_dmg)
	put_int(STR_MONSTER);
    else
	put_string(st->s_dmg);
}

static void
get_stats(struct stats *st, int type)
{
    int tag;

    GET(*st);
    st->s_dmg = get_string(&tag);
    if (tag == STR_MONSTER && isupper(type))
	st->s_dmg = monsters[type-'A'].m_stats.s_dmg;
}

static void
put_thing(struct thing *tp)
{
    struct thing t = *tp;
    int i;

    t.t_dest = NULL;				/* written below */
    t.t_pack = NULL;
    t.t_stats.s_dmg = NULL;
    PUT(t);
    if (tp->t_dest == NULL)
	put_int(DEST_NULL);
    else if (tp->t_dest == &hero)
	put_int(DEST_HERO);
    else
    {
	for (i = 0; i < MAXROOMS; i++)
	    if (tp->t_dest == &rooms[i].r_gold)
		break;
	/* Nothing else is ever a destination; chase the hero if so */
	put_int(i < MAXROOMS ? i : DEST_HERO);
    }
    put_stats(&tp->t_stats, tp->t_type);
    put_obj_list(tp->t_pack);
}

static void
get_thing(struct thing *tp)
{
    int i;

    GET(*tp);
    i = get_int();
    if (i == DEST_NULL)
	tp->t_dest = NULL;
    else if (i >= 0 && i < MAXROOMS)
	tp->t_dest = &rooms[i].r_gold;
    else
	tp->t_dest = &hero;
    get_stats(&tp->t_stats, tp->t_type);
    tp->t_pack = get_obj_list();
}

static void
put_mon_list(struct linked_list *l)
{
    put_int(list_len(l));
    for (; l != NULL; l = next(l))
	put_thing((struct thing *) ldata(l));
}

static struct linked_list *
get_mon_list()
{
    struct linked_list *head = NULL, *tail = NULL, *item;
    int n;

    n = get_int();
    if (n < 0 || n > 1000)
    {
	sbad = TRUE;
	return NULL;
    }
    while (n-- && !sbad)
    {
	item = new_item(sizeof (struct thing));
	get_thing((struct thing *) ldata(item));
	if (tail == NULL)
	    head = item;
	else
	{
	    tail->l_next = item;
	    item->l_prev = tail;
	}
	tail = item;
    }
    return head;
}

/*
 * Daemons and fuses: the function is saved as an index into d_funcs
 */

static void
put_daemons()
{
    struct delayed_action *d;
    int i;

    for (d = d_list; d < &d_list[MAXDAEMONS]; d++)
    {
	PUT(d->d_type);
	for (i = 0; i < NDFUNCS; i++)
	    if (d->d_func == d_funcs[i])
		break;
	put_int(d->d_type != 0 && i < NDFUNCS ? i : -1);
	PUT(d->d_arg);
	PUT(d->d_time);
    }
}

static void
get_daemons()
{
    struct delayed_action *d;
    int i;

    for (d = d_list; d < &d_list[MAXDAEMONS]; d++)
    {
	GET(d->d_type);
	i = get_int();
	GET(d->d_arg);
	GET(d->d_time);
	if (i >= 0 && i < NDFUNCS)
	    d->d_func = d_funcs[i];
	else
	{
	    d->d_func = NULL;
	    d->d_type = 0;		/* EMPTY */
	}
    }
}

/*
 * Screen windows: every cell, as written.  The map (stdscr), what the
 * player has seen (cw) and where the monsters are (mw).
 */

static void
put_window(WINDOW *win)
{
    int y, x, rows, cols;
    unsigned int ch;

    getmaxyx(win, rows, cols);
    put_int(rows);
    put_int(cols);
    for (y = 0; y < rows; y++)
	for (x = 0; x < cols; x++)
	{
	    ch = mvwinch(win, y, x);
	    PUT(ch);
	}
}

struct saved_win {
    int rows, cols;
    unsigned int *cells;
};

static void
get_window(struct saved_win *sw)
{
    int n;

    sw->rows = get_int();
    sw->cols = get_int();
    if (sw->rows < 0 || sw->cols < 0 || sw->rows > 1000 || sw->cols > 1000)
    {
	sbad = TRUE;
	sw->rows = sw->cols = 0;
    }
    n = sw->rows * sw->cols;
    sw->cells = (unsigned int *) malloc((n ? n : 1) * sizeof *sw->cells);
    get_bytes(sw->cells, n * sizeof *sw->cells);
}

/*
 * Copy a saved window into a real one, clipped to the current size
 */
static void
fill_window(WINDOW *win, struct saved_win *sw)
{
    int y, x, rows, cols;

    getmaxyx(win, rows, cols);
    werase(win);
    for (y = 0; y < sw->rows && y < rows; y++)
	for (x = 0; x < sw->cols && x < cols; x++)
	    mvwaddch(win, y, x, sw->cells[y * sw->cols + x]);
    free(sw->cells);
}

/*
 * Everything except the windows, in one place so the save and the
 * restore cannot drift apart.  io is put_bytes or get_bytes.
 */
static void
state_io(void (*io)())
{
#define IO(x)	(*io)(&(x), sizeof (x))
    /* numbers */
    IO(level); IO(purse); IO(ntraps); IO(no_move); IO(no_command);
    IO(inpack); IO(max_hp); IO(lastscore); IO(no_food); IO(seed);
    IO(count); IO(dnum); IO(fung_hit); IO(quiet); IO(max_level);
    IO(food_left); IO(group); IO(hungry_state); IO(wand_between);
    IO(take); IO(runch);
    /* flags */
    IO(running); IO(wizard); IO(after); IO(notify); IO(fight_flush);
    IO(terse); IO(door_stop); IO(jump); IO(slow_invent); IO(firstmove);
    IO(waswizard); IO(askme); IO(amulet);
    IO(s_know); IO(p_know); IO(r_know); IO(ws_know);
    /* the level */
    IO(rooms); IO(traps); IO(oldpos); IO(delta);
    /* writable strings */
    IO(huh); IO(whoami); IO(fruit); IO(fung_dmg); IO(lvl_mons);
    IO(wand_mons);
#undef IO
}

void save_file(savef)
register FILE *savef;
{
    STAT sbuf;

    wmove(cw, LINES-1, 0);
    draw(cw);
    fstat(fileno(savef), &sbuf);

    sfp = savef;
    sep = encstr;

    memset(&hdr, 0, sizeof hdr);
    strncpy(hdr.h_magic, SAVE_MAGIC, sizeof hdr.h_magic - 1);
    hdr.h_format = SAVE_FORMAT;
    strncpy(hdr.h_version, version, sizeof hdr.h_version - 1);
    hdr.h_dev = sbuf.st_dev;
    hdr.h_ino = sbuf.st_ino;
    hdr.h_ctime = sbuf.st_ctime;
    PUT(hdr);

    state_io(put_bytes);

    /* names of things for this game, and the player's guesses */
    put_strs(s_names, MAXSCROLLS);
    put_strs(p_colors, MAXPOTIONS);
    put_strs(r_stones, MAXRINGS);
    put_strs(ws_made, MAXSTICKS);
    put_strs(ws_type, MAXSTICKS);
    put_strs(s_guess, MAXSCROLLS);
    put_strs(p_guess, MAXPOTIONS);
    put_strs(r_guess, MAXRINGS);
    put_strs(ws_guess, MAXSTICKS);

    /* cumulative probabilities, as set up by init_*() */
    put_probs(things, NUMTHINGS);
    put_probs(s_magic, MAXSCROLLS);
    put_probs(p_magic, MAXPOTIONS);
    put_probs(r_magic, MAXRINGS);
    put_probs(ws_magic, MAXSTICKS);

    /* the player, what he carries and uses */
    put_thing(&player);
    put_stats(&max_stats, 0);
    put_int(obj_index(pack, cur_weapon));
    put_int(obj_index(pack, cur_armor));
    put_int(obj_index(pack, cur_ring[LEFT]));
    put_int(obj_index(pack, cur_ring[RIGHT]));

    /* the rest of the level */
    put_obj_list(lvl_obj);
    put_mon_list(mlist);
    put_daemons();

    put_window(stdscr);
    put_window(cw);
    put_window(mw);

    fclose(savef);
}

int restore(file, envp)
register char *file;
char **envp;
{
    STAT sbuf2;
    struct saved_win sw_std, sw_cw, sw_mw;
    struct object *weap, *arm, *lring, *rring;
    int i;

    if (strcmp(file, "-r") == 0)
	file = file_name;
    if ((sfp = fopen(file, "r")) == NULL)
    {
	perror(file);
	return FALSE;
    }
    sep = encstr;
    sbad = FALSE;

    GET(hdr);
    hdr.h_magic[sizeof hdr.h_magic - 1] = '\0';
    hdr.h_version[sizeof hdr.h_version - 1] = '\0';
    if (sbad || strcmp(hdr.h_magic, SAVE_MAGIC) != 0
	|| hdr.h_format != SAVE_FORMAT
	|| strncmp(hdr.h_version, version, sizeof hdr.h_version - 1) != 0)
    {
	printf("Sorry, saved game is out of date.\n");
	return FALSE;
    }

    state_io(get_bytes);

    get_strs(s_names, MAXSCROLLS);
    get_strs(p_colors, MAXPOTIONS);
    get_strs(r_stones, MAXRINGS);
    get_strs(ws_made, MAXSTICKS);
    get_strs(ws_type, MAXSTICKS);
    get_strs(s_guess, MAXSCROLLS);
    get_strs(p_guess, MAXPOTIONS);
    get_strs(r_guess, MAXRINGS);
    get_strs(ws_guess, MAXSTICKS);

    get_probs(things, NUMTHINGS);
    get_probs(s_magic, MAXSCROLLS);
    get_probs(p_magic, MAXPOTIONS);
    get_probs(r_magic, MAXRINGS);
    get_probs(ws_magic, MAXSTICKS);

    get_thing(&player);
    get_stats(&max_stats, 0);
    i = get_int(); weap = index_obj(pack, i);
    i = get_int(); arm = index_obj(pack, i);
    i = get_int(); lring = index_obj(pack, i);
    i = get_int(); rring = index_obj(pack, i);
    cur_weapon = weap;
    cur_armor = arm;
    cur_ring[LEFT] = lring;
    cur_ring[RIGHT] = rring;

    lvl_obj = get_obj_list();
    mlist = get_mon_list();
    get_daemons();

    get_window(&sw_std);
    get_window(&sw_cw);
    get_window(&sw_mw);

    if (sbad)
    {
	printf("Sorry, saved game is damaged.\n");
	return FALSE;
    }

    /*
     * we do not close the file so that we will have a hold of the
     * inode for as long as possible
     */
    fstat(fileno(sfp), &sbuf2);
    if (!wizard)
    {
	if (sbuf2.st_ino != hdr.h_ino || sbuf2.st_dev != hdr.h_dev)
	{
	    printf("Sorry, saved game is not in the same file.\n");
	    return FALSE;
	}
	else if (sbuf2.st_ctime - hdr.h_ctime > 15)
	{
	    printf("Sorry, file has been touched.\n");
	    return FALSE;
	}
    }

    /*
     * defeat multiple restarting from the same place
     */
    if (!wizard)
    {
	if (sbuf2.st_nlink != 1)
	{
	    printf("Cannot restore from a linked file\n");
	    return FALSE;
	}
	else if (unlink(file) < 0)
	{
	    printf("Cannot unlink file\n");
	    return FALSE;
	}
    }

    strncpy(file_name, file, sizeof file_name - 1);
    file_name[sizeof file_name - 1] = '\0';

    /*
     * Start up the screen and put the level back on it
     */
    initscr();
    setup();
    cw = newwin(LINES, COLS, 0, 0);
    mw = newwin(LINES, COLS, 0, 0);
    hw = newwin(LINES, COLS, 0, 0);
    fill_window(stdscr, &sw_std);
    fill_window(cw, &sw_cw);
    fill_window(mw, &sw_mw);

    /*
     * Say when it was saved.  ctime() ends in a newline and a long path
     * would wrap; either would blank part of the map on line 1.
     */
    {
	char buf[BUFSIZ];

	snprintf(buf, sizeof buf, "%s: %.24s", file, ctime(&sbuf2.st_mtime));
	if (COLS > 0 && COLS < sizeof buf)
	    buf[COLS - 1] = '\0';
	mvwaddstr(cw, 0, 0, buf);
	mpos = 0;
    }
    clearok(curscr, TRUE);
    touchwin(cw);
    status();
    srand(getpid() ^ time(NULL));
    playit();
    /*NOTREACHED*/
    return FALSE;
}

/*
 * perform an encrypted write
 */
void encwrite(char *start, unsigned int size, FILE *outf) {
  register char *ep;

  ep = encstr;

  while (size--) {
    putc(*start++ ^ *ep++, outf);
    if (*ep == '\0')
      ep = encstr;
  }
}

/*
 * perform an encrypted read
 */
int encread(char *start, unsigned int size, int inf) {
  register char *ep;
  register int read_size;

  if ((read_size = read(inf, start, size)) == -1 || read_size == 0)
    return read_size;

  ep = encstr;

  while (size--) {
    *start++ ^= *ep++;
    if (*ep == '\0')
      ep = encstr;
  }
  return read_size;
}
