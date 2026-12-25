export namespace app {
	
	export class LogEntry {
	    time: string;
	    message: string;
	
	    static createFrom(source: any = {}) {
	        return new LogEntry(source);
	    }
	
	    constructor(source: any = {}) {
	        if ('string' === typeof source) source = JSON.parse(source);
	        this.time = source["time"];
	        this.message = source["message"];
	    }
	}
	export class Booking {
	    id: string;
	    clubName: string;
	    className: string;
	    trainer: string;
	    start: string;
	    opensAt: string;
	    joinWaitlist: boolean;
	    state: string;
	    outcome: string;
	    log: LogEntry[];
	
	    static createFrom(source: any = {}) {
	        return new Booking(source);
	    }
	
	    constructor(source: any = {}) {
	        if ('string' === typeof source) source = JSON.parse(source);
	        this.id = source["id"];
	        this.clubName = source["clubName"];
	        this.className = source["className"];
	        this.trainer = source["trainer"];
	        this.start = source["start"];
	        this.opensAt = source["opensAt"];
	        this.joinWaitlist = source["joinWaitlist"];
	        this.state = source["state"];
	        this.outcome = source["outcome"];
	        this.log = this.convertValues(source["log"], LogEntry);
	    }
	
		convertValues(a: any, classs: any, asMap: boolean = false): any {
		    if (!a) {
		        return a;
		    }
		    if (a.slice && a.map) {
		        return (a as any[]).map(elem => this.convertValues(elem, classs));
		    } else if ("object" === typeof a) {
		        if (asMap) {
		            for (const key of Object.keys(a)) {
		                a[key] = new classs(a[key]);
		            }
		            return a;
		        }
		        return new classs(a);
		    }
		    return a;
		}
	}
	export class Club {
	    id: number;
	    name: string;
	
	    static createFrom(source: any = {}) {
	        return new Club(source);
	    }
	
	    constructor(source: any = {}) {
	        if ('string' === typeof source) source = JSON.parse(source);
	        this.id = source["id"];
	        this.name = source["name"];
	    }
	}
	
	export class Session {
	    signedIn: boolean;
	    url: string;
	    login: string;
	    windowHours: number;
	    lastClubId: number;
	    schedulingActive: boolean;
	    problem: string;
	
	    static createFrom(source: any = {}) {
	        return new Session(source);
	    }
	
	    constructor(source: any = {}) {
	        if ('string' === typeof source) source = JSON.parse(source);
	        this.signedIn = source["signedIn"];
	        this.url = source["url"];
	        this.login = source["login"];
	        this.windowHours = source["windowHours"];
	        this.lastClubId = source["lastClubId"];
	        this.schedulingActive = source["schedulingActive"];
	        this.problem = source["problem"];
	    }
	}
	export class TimetableClass {
	    id: number;
	    name: string;
	    trainer: string;
	    start: string;
	    minutes: number;
	    limit: number;
	    available: number;
	    action: string;
	    reason: string;
	    opensAt: string;
	    scheduledId: string;
	
	    static createFrom(source: any = {}) {
	        return new TimetableClass(source);
	    }
	
	    constructor(source: any = {}) {
	        if ('string' === typeof source) source = JSON.parse(source);
	        this.id = source["id"];
	        this.name = source["name"];
	        this.trainer = source["trainer"];
	        this.start = source["start"];
	        this.minutes = source["minutes"];
	        this.limit = source["limit"];
	        this.available = source["available"];
	        this.action = source["action"];
	        this.reason = source["reason"];
	        this.opensAt = source["opensAt"];
	        this.scheduledId = source["scheduledId"];
	    }
	}

}

