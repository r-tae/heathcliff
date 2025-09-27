package main

import (
	"bytes"
	"context"
	"strings"
	"slices"
	"fmt"
	"net/http"
	"io"
	"log"
	"image"
	"image/gif"
	"database/sql"
	_ "github.com/mattn/go-sqlite3"
	"encoding/json"
	"golang.org/x/image/draw"

	"github.com/wailsapp/wails/v2/pkg/runtime"
)

// TODO: query functionality
// TODO: count for each tag

// TODO: handle comic properties
/*
characters
location
businesses
helmet (multiple types)
tank (multiple types)
gag (cat on head; other things on head; bro; its me; fire-breathing; gum)
other elements (snowman, swearing, singing, painting)
who's talking
*/

// App struct
type App struct {
	ctx context.Context
}

type comic struct {
	Date string `json:"date"`
	Image []byte `json:"image"`
	Themes []string `json:"themes"`
}

// NewApp creates a new App application struct
func NewApp() *App {
	return &App{}
}

// startup is called at application startup
func (a *App) startup(ctx context.Context) {
	// Perform your setup here
	a.ctx = ctx
}

// domReady is called after front-end resources have been loaded
func (a App) domReady(ctx context.Context) {
	db, err := sql.Open("sqlite3", "./cliffbase.db")
	if err != nil {
		log.Fatal(err)
	}
	defer db.Close()

	runtime.EventsEmit(ctx, "initialData", listComics(db))
	// Add your action here
}

func listComics(db *sql.DB) []comic {
	// \1
	rows, err := db.Query(`
		select date, image, group_concat(coalesce(tag, ''), X'1E') tags from comics
		left join comic_tag on comics.date = comic_date
		group by date
	`)
	if err != nil {
		log.Fatal(err)
	}
	defer rows.Close()

	var res strings.Builder
	var comics []comic

	for rows.Next() {
		var date string
		var image []byte
		var tags string

		err = rows.Scan(&date, &image, &tags)
		if err != nil {
			log.Fatal(err)
		}
		res.WriteString(date)
		res.WriteString(", ")
		
		nonEmptyTags := slices.DeleteFunc(strings.Split(tags, "\u001E"), func(e string) bool {
			return e == ""
		})
		comics = append(comics, comic{
			Date: date,
			Image: image,
			Themes: nonEmptyTags,
		})
	}
	err = rows.Err()
	if err != nil {
		log.Fatal(err)
	}

	// comicsJson, err := json.Marshal(comics)
	// fmt.Println("%s", comics)
    // if err != nil {
	// 	panic(err)
    // }

	return comics
}

// beforeClose is called when the application is about to quit,
// either by clicking the window close button or calling runtime.Quit.
// Returning true will cause the application to continue, false will continue shutdown as normal.
func (a *App) beforeClose(ctx context.Context) (prevent bool) {
	return false
}

// shutdown is called at application termination
func (a *App) shutdown(ctx context.Context) {
	// Perform your teardown here
}


func (a *App) Greet(name string) string {
	// return fmt.Sprintf("Hello %s, It's show time!", name)
	
	v := getComic(name)
	fmt.Println("should have saved now..")
	return getImage(v)
}

func (a *App) LoadComics(dates []string) []comic {
	// return fmt.Sprintf("Hello %s, It's show time!", name)
	var comics []comic

	for _, date := range dates {
		image := getImage(getComic(date))
		comics = append(comics, comic{
			Date: date,
			Image: []byte(image),
			Themes: []string{},
		})
	}

	return comics
	// fmt.Println("should have saved now..")
}


func (a *App) Save(comics []comic) string {
	db, err := sql.Open("sqlite3", "./cliffbase.db")
	if err != nil {
		panic(err)
	}
	defer db.Close()

	for _, c := range comics {
		tx, err := db.Begin()
		if err != nil {
			panic(err)
		}
		tx.Exec("insert into comics(date, image) values(?, ?)", &c.Date, &c.Image)

		tx.Exec("delete from comic_tag where comic_tag.comic_date = ?", &c.Date)

		stmt, err := tx.Prepare("insert into comic_tag(comic_date, tag) values(?, ?)")
		if err != nil {
			panic(err)
		}
		defer stmt.Close()
		for _, tag := range c.Themes {
			stmt.Exec(&c.Date, &tag)
		}

		err = tx.Commit()
		if err != nil {
			panic(err)
		}
	}

	return "Finished"
}

func getImage(url string) string {
	response, err := http.Get(url)
	if err != nil {
		panic(err)
	}
	defer response.Body.Close()

	buf := bytes.NewBuffer([]byte(""))

	// TODO: instead of saving to file, put it in database
	// output, err := os.Create("your_image_resized.gif")
	// if err != nil {
	// 	panic(err)
	// }
	// defer output.Close()

	src, err := gif.Decode(response.Body)
	if err != nil {
		panic(err)
	}

	dst := image.NewRGBA(image.Rect(0, 0, (src.Bounds().Max.X/3)+50, (src.Bounds().Max.Y/3)+50))
	draw.NearestNeighbor.Scale(dst, dst.Rect, src, src.Bounds(), draw.Over, nil)

	gif.Encode(buf, dst, &gif.Options{
		NumColors: 256,
		Quantizer: nil,
		Drawer: nil,
	})

	return buf.String()
}

// TODO: get comic by date
// TODO: compress file
// TODO: store in database
// TODO: initialise database
// TODO: maybe migrations
// TODO: characters table (id, name, imageblob) *-* comics

func getComic(date string) string {
	var res Response
	// return `https://fxgocomics.com/api/v1/comics/heathcliff/strips/${date}`
	url := fmt.Sprintf("https://fxgocomics.com/api/v1/comics/heathcliff/strips/%s", date)
	response, err := http.Get(url)
	if err != nil {
		panic(err)
	}
	defer response.Body.Close()
	body, err := io.ReadAll(response.Body)

	if err != nil {
		panic(err)
	}

	// this is where the magic happens, I pass a pointer of type Person and Go'll do the rest
	err = json.Unmarshal(body, &res)

	if err != nil {
		panic(err)
	}
	return res.ImageUrl
}

type Response struct {
	Title string `json:"title"` // "Heathcliff - March 1, 2008",
	CanonicalUrl string `json:"canonicalUrl"` // "https://www.gocomics.com/heathcliff/2008/03/01",
	ImageUrl string `json:"imageUrl"` // "https://featureassets.gocomics.com/assets/ab8bd4705ebf012ee3bf00163e41dd5b",
	Published string `json:"published"` // "2008-03-01",
	Series Series `json:"series`
}

type Series struct {
	Name string `json:"name"`  // "Heathcliff",
	Author string `json:"author"` // "Peter Gallagher and George Gately",
	Genre string `json:"genre"` // "Comics",
	Language string `json:"language"` // "English",
	IconUrl string `json:"iconUrl"` // "https://gocomicscmsassets.gocomics.com/staging-assets/assets/Global_Feature_Badge_Healthcliff_600_897f964629.png?optimizer=image&amp;width=2800&amp;quality=75"
}
