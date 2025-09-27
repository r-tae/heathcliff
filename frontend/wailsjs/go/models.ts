export namespace main {
	
	export class comic {
	    date: string;
	    image: number[];
	    themes: string[];
	
	    static createFrom(source: any = {}) {
	        return new comic(source);
	    }
	
	    constructor(source: any = {}) {
	        if ('string' === typeof source) source = JSON.parse(source);
	        this.date = source["date"];
	        this.image = source["image"];
	        this.themes = source["themes"];
	    }
	}

}

