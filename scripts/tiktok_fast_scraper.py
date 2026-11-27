import argparse
import json
import random
import sqlite3
import threading
import time
from concurrent.futures import ThreadPoolExecutor, as_completed
from datetime import datetime

import pandas as pd
import requests
from bs4 import BeautifulSoup


# ============================================================
# FILES / SETTINGS
# ============================================================

INPUT_FILE = "data/processed/metadata_scrape_input.csv"
DB_FILE = "data/processed/tiktok_metadata.db"

DEFAULT_WORKERS = 8
CHUNK_SIZE = 1000

# A temporarily blocked video may be retried on later runs.
# After this many separate runs, we stop retrying it.
BLOCK_LIMIT = 3

HEADERS = {
    "User-Agent": (
        "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) "
        "AppleWebKit/537.36 (KHTML, like Gecko) "
        "Chrome/155.0.0.0 Safari/537.36"
    ),
    "Accept": (
        "text/html,application/xhtml+xml,"
        "application/xml;q=0.9,*/*;q=0.8"
    ),
    "Accept-Language": "en-US,en;q=0.8",
}

URL_TEMPLATE = "https://www.tiktokv.com/share/video/{}/"


# ============================================================
# ADAPTIVE THROTTLE
# ============================================================

class Throttle:
    """
    Shared delay across workers.

    Starts conservatively.
    Speeds up when TikTok responds successfully.
    Slows down if page requests appear blocked.
    """

    def __init__(
        self,
        start=0.25,
        floor=0.0,
        ceiling=8.0,
        cooldown=5.0
    ):
        self.delay = start
        self.floor = floor
        self.ceiling = ceiling
        self.cooldown = cooldown

        self.pause_until = 0.0
        self.lock = threading.Lock()

    def wait(self):
        with self.lock:
            delay = self.delay
            pause_until = self.pause_until

        remaining_pause = max(
            0.0,
            pause_until - time.time()
        )

        if remaining_pause > 0:
            time.sleep(remaining_pause)

        jitter = random.uniform(
            0,
            max(0.05, delay / 2)
        )

        time.sleep(delay + jitter)

    def success(self):
        with self.lock:
            self.delay = max(
                self.floor,
                self.delay - 0.02
            )

    def blocked(self):
        with self.lock:
            self.delay = min(
                self.ceiling,
                max(self.delay, 0.20) * 1.6
            )

            self.pause_until = (
                time.time() + self.cooldown
            )


throttle = Throttle()


# ============================================================
# SHARED HTTP SESSION
# ============================================================

session = requests.Session()
session.headers.update(HEADERS)


# ============================================================
# DATABASE
# ============================================================

def connect_db():
    con = sqlite3.connect(DB_FILE)

    con.execute(
        "PRAGMA journal_mode=WAL"
    )

    con.execute(
        """
        CREATE TABLE IF NOT EXISTS videos (
            video_id TEXT PRIMARY KEY,
            canonical_url TEXT,

            status TEXT,
            blocks INTEGER DEFAULT 0,

            create_time TEXT,
            description TEXT,
            duration REAL,

            play_count INTEGER,
            like_count INTEGER,
            comment_count INTEGER,
            share_count INTEGER,
            favorite_count INTEGER,

            author_id TEXT,
            author_username TEXT,
            author_name TEXT,
            author_verified INTEGER,

            author_followers INTEGER,
            author_following INTEGER,
            author_hearts INTEGER,
            author_video_count INTEGER,

            music_id TEXT,
            music_title TEXT,
            music_author TEXT,

            hashtags TEXT,

            reason TEXT,

            raw_json TEXT,

            updated_at TEXT
        )
        """
    )

    con.commit()

    return con


# ============================================================
# LOAD UNIQUE VIDEO IDS
# ============================================================

def initialize_database(con):
    print("\nLoading TikTok scrape input...")

    df = pd.read_csv(
        INPUT_FILE,
        dtype={
            "video_id": str,
            "canonical_url": str
        }
    )

    df["video_id"] = (
        df["video_id"]
        .astype(str)
        .str.strip()
    )

    df = (
        df
        .dropna(subset=["video_id"])
        .drop_duplicates(subset=["video_id"])
    )

    rows = []

    for _, row in df.iterrows():

        video_id = str(row["video_id"])

        if (
            "canonical_url" in df.columns
            and pd.notna(row.get("canonical_url"))
        ):
            url = str(row["canonical_url"])
        else:
            url = URL_TEMPLATE.format(video_id)

        rows.append(
            (
                video_id,
                url
            )
        )

    con.executemany(
        """
        INSERT OR IGNORE INTO videos (
            video_id,
            canonical_url
        )
        VALUES (?, ?)
        """,
        rows
    )

    con.commit()

    print(
        f"Unique video IDs registered: {len(rows):,}"
    )


# ============================================================
# METADATA EXTRACTION
# ============================================================

def extract_metadata(item):
    stats = item.get(
        "stats",
        {}
    ) or {}

    author = item.get(
        "author",
        {}
    ) or {}

    author_stats = item.get(
        "authorStats",
        {}
    ) or {}

    video = item.get(
        "video",
        {}
    ) or {}

    music = item.get(
        "music",
        {}
    ) or {}

    challenges = item.get(
        "challenges",
        []
    ) or []

    hashtags = []

    for challenge in challenges:
        if isinstance(challenge, dict):
            title = challenge.get("title")

            if title:
                hashtags.append(title)

    return {
        "create_time": item.get("createTime"),

        "description": item.get("desc"),

        "duration": video.get("duration"),

        "play_count": stats.get("playCount"),
        "like_count": stats.get("diggCount"),
        "comment_count": stats.get("commentCount"),
        "share_count": stats.get("shareCount"),
        "favorite_count": stats.get("collectCount"),

        "author_id": author.get("id"),
        "author_username": author.get("uniqueId"),
        "author_name": author.get("nickname"),

        "author_verified": (
            1 if author.get("verified") else 0
        ),

        "author_followers": author_stats.get(
            "followerCount"
        ),

        "author_following": author_stats.get(
            "followingCount"
        ),

        "author_hearts": author_stats.get(
            "heartCount"
        ),

        "author_video_count": author_stats.get(
            "videoCount"
        ),

        "music_id": music.get("id"),
        "music_title": music.get("title"),
        "music_author": music.get("authorName"),

        "hashtags": json.dumps(
            hashtags,
            ensure_ascii=False
        )
    }


# ============================================================
# FETCH ONE VIDEO
# ============================================================

def fetch(video_id, canonical_url):
    """
    Returns:

    video_id
    status = ok / unavailable / blocked
    metadata
    reason
    raw_json
    """

    throttle.wait()

    try:

        response = session.get(
            canonical_url,
            timeout=20
        )

        response.raise_for_status()

        html = response.text

        soup = BeautifulSoup(
            html,
            "html.parser"
        )

        tag = soup.find(
            "script",
            id="__UNIVERSAL_DATA_FOR_REHYDRATION__"
        )

        if (
            tag is None
            or tag.string is None
        ):
            throttle.blocked()

            return {
                "video_id": video_id,
                "status": "blocked",
                "metadata": None,
                "reason": "No hydration JSON found",
                "raw_json": None
            }

        page = json.loads(
            tag.string
        )

    except (
        requests.RequestException,
        json.JSONDecodeError,
        TypeError,
        AttributeError,
        ValueError
    ) as error:

        throttle.blocked()

        return {
            "video_id": video_id,
            "status": "blocked",
            "metadata": None,
            "reason": str(error),
            "raw_json": None
        }

    throttle.success()

    try:

        detail = (
            page
            .get("__DEFAULT_SCOPE__", {})
            .get("webapp.video-detail", {})
        )

        item = (
            detail
            .get("itemInfo", {})
            .get("itemStruct", {})
        )

        if not item.get("id"):

            reason = (
                detail.get("statusMsg")
                or "Video unavailable / private / deleted / region restricted"
            )

            return {
                "video_id": video_id,
                "status": "unavailable",
                "metadata": None,
                "reason": reason,
                "raw_json": json.dumps(
                    detail,
                    ensure_ascii=False
                )
            }

        metadata = extract_metadata(
            item
        )

        return {
            "video_id": video_id,
            "status": "ok",
            "metadata": metadata,
            "reason": None,
            "raw_json": json.dumps(
                item,
                ensure_ascii=False
            )
        }

    except Exception as error:

        return {
            "video_id": video_id,
            "status": "blocked",
            "metadata": None,
            "reason": f"Parsing error: {error}",
            "raw_json": None
        }


# ============================================================
# WRITE RESULT TO DATABASE
# ============================================================

def save_result(con, result):

    video_id = result["video_id"]
    status = result["status"]

    now = datetime.now().isoformat()

    if status == "blocked":

        row = con.execute(
            """
            SELECT blocks
            FROM videos
            WHERE video_id = ?
            """,
            (video_id,)
        ).fetchone()

        current_blocks = (
            row[0] if row else 0
        )

        new_blocks = current_blocks + 1

        if new_blocks >= BLOCK_LIMIT:
            final_status = "gave_up"
        else:
            # NULL means retry on another run
            final_status = None

        con.execute(
            """
            UPDATE videos
            SET
                blocks = ?,
                status = ?,
                reason = ?,
                updated_at = ?
            WHERE video_id = ?
            """,
            (
                new_blocks,
                final_status,
                result["reason"],
                now,
                video_id
            )
        )

        return

    if status == "unavailable":

        con.execute(
            """
            UPDATE videos
            SET
                status = 'unavailable',
                reason = ?,
                raw_json = ?,
                updated_at = ?
            WHERE video_id = ?
            """,
            (
                result["reason"],
                result["raw_json"],
                now,
                video_id
            )
        )

        return

    metadata = result["metadata"]

    con.execute(
        """
        UPDATE videos
        SET
            status = 'ok',

            create_time = ?,
            description = ?,
            duration = ?,

            play_count = ?,
            like_count = ?,
            comment_count = ?,
            share_count = ?,
            favorite_count = ?,

            author_id = ?,
            author_username = ?,
            author_name = ?,
            author_verified = ?,

            author_followers = ?,
            author_following = ?,
            author_hearts = ?,
            author_video_count = ?,

            music_id = ?,
            music_title = ?,
            music_author = ?,

            hashtags = ?,

            reason = NULL,
            raw_json = ?,

            updated_at = ?

        WHERE video_id = ?
        """,
        (
            metadata["create_time"],
            metadata["description"],
            metadata["duration"],

            metadata["play_count"],
            metadata["like_count"],
            metadata["comment_count"],
            metadata["share_count"],
            metadata["favorite_count"],

            metadata["author_id"],
            metadata["author_username"],
            metadata["author_name"],
            metadata["author_verified"],

            metadata["author_followers"],
            metadata["author_following"],
            metadata["author_hearts"],
            metadata["author_video_count"],

            metadata["music_id"],
            metadata["music_title"],
            metadata["music_author"],

            metadata["hashtags"],

            result["raw_json"],

            now,

            video_id
        )
    )


# ============================================================
# SELECT VIDEOS FOR THIS RUN
# ============================================================

def get_todo(
    con,
    limit=None
):

    query = """
        SELECT
            video_id,
            canonical_url
        FROM videos
        WHERE status IS NULL
        ORDER BY video_id
    """

    if limit is not None:
        query += f" LIMIT {int(limit)}"

    return con.execute(
        query
    ).fetchall()


# ============================================================
# STATUS SUMMARY
# ============================================================

def print_status(con):

    print("\nCurrent database status:")

    rows = con.execute(
        """
        SELECT
            COALESCE(status, 'pending'),
            COUNT(*)
        FROM videos
        GROUP BY status
        ORDER BY COUNT(*) DESC
        """
    ).fetchall()

    for status, count in rows:
        print(
            f"{status:12s}: {count:,}"
        )


# ============================================================
# MAIN SCRAPER
# ============================================================

def run_scraper(
    workers,
    limit
):

    con = connect_db()

    initialize_database(
        con
    )

    print_status(
        con
    )

    todo = get_todo(
        con,
        limit=limit
    )

    print(
        f"\nVideos selected for this run: "
        f"{len(todo):,}"
    )

    if len(todo) == 0:
        print("\nNothing left to scrape.")
        con.close()
        return

    adapter = requests.adapters.HTTPAdapter(
        pool_connections=workers,
        pool_maxsize=workers
    )

    session.mount(
        "https://",
        adapter
    )

    start_time = time.time()

    processed = 0
    ok_count = 0
    unavailable_count = 0
    blocked_count = 0

    print(
        f"\nStarting scraper with "
        f"{workers} internal workers...\n"
    )

    with ThreadPoolExecutor(
        max_workers=workers
    ) as pool:

        for chunk_start in range(
            0,
            len(todo),
            CHUNK_SIZE
        ):

            chunk = todo[
                chunk_start:
                chunk_start + CHUNK_SIZE
            ]

            futures = {
                pool.submit(
                    fetch,
                    video_id,
                    url
                ): video_id
                for video_id, url in chunk
            }

            for future in as_completed(
                futures
            ):

                result = future.result()

                save_result(
                    con,
                    result
                )

                processed += 1

                if result["status"] == "ok":
                    ok_count += 1

                elif result["status"] == "unavailable":
                    unavailable_count += 1

                elif result["status"] == "blocked":
                    blocked_count += 1

            # Save whole completed chunk to disk
            con.commit()

            elapsed_hours = (
                time.time() - start_time
            ) / 3600

            rate = (
                processed / elapsed_hours
                if elapsed_hours > 0
                else 0
            )

            print(
                "\n----------------------------------------"
            )

            print(
                f"{processed:,} processed"
                f" | ok: {ok_count:,}"
                f" | unavailable: {unavailable_count:,}"
                f" | blocked: {blocked_count:,}"
            )

            print(
                f"Current adaptive delay: "
                f"{throttle.delay:.2f}s"
            )

            print(
                f"Overall processing rate: "
                f"{rate:,.0f} videos/hour"
            )

            print(
                "----------------------------------------\n"
            )

    con.commit()

    total_seconds = (
        time.time() - start_time
    )

    total_minutes = (
        total_seconds / 60
    )

    total_hours = (
        total_seconds / 3600
    )

    print("\n========================================")
    print("SCRAPE RUN COMPLETE")
    print("========================================")

    print(
        f"Processed: {processed:,}"
    )

    print(
        f"OK: {ok_count:,}"
    )

    print(
        f"Unavailable: {unavailable_count:,}"
    )

    print(
        f"Blocked this run: {blocked_count:,}"
    )

    print(
        f"Elapsed minutes: {total_minutes:.2f}"
    )

    if total_hours > 0:
        print(
            f"Processed per hour: "
            f"{processed / total_hours:,.0f}"
        )

        print(
            f"Successful metadata/hour: "
            f"{ok_count / total_hours:,.0f}"
        )

    if processed > 0:

        print(
            f"OK rate: "
            f"{100 * ok_count / processed:.1f}%"
        )

        print(
            f"Unavailable rate: "
            f"{100 * unavailable_count / processed:.1f}%"
        )

        print(
            f"Blocked rate: "
            f"{100 * blocked_count / processed:.1f}%"
        )

    print_status(
        con
    )

    con.close()


# ============================================================
# COMMAND LINE
# ============================================================

if __name__ == "__main__":

    parser = argparse.ArgumentParser()

    parser.add_argument(
        "--workers",
        type=int,
        default=DEFAULT_WORKERS
    )

    parser.add_argument(
        "--limit",
        type=int,
        default=None,
        help=(
            "Maximum videos to process in this run. "
            "Leave out for full scrape."
        )
    )

    args = parser.parse_args()

    run_scraper(
        workers=args.workers,
        limit=args.limit
    )
