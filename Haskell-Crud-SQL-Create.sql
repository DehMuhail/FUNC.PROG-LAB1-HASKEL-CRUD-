
SET NAMES utf8mb4;


CREATE DATABASE sports_faculty
  CHARACTER SET utf8mb4
  COLLATE utf8mb4_0900_ai_ci;
USE sports_faculty;




CREATE TABLE persons (
  person_id   INT NOT NULL AUTO_INCREMENT,
  role        ENUM('student','teacher') NOT NULL,
  first_name  VARCHAR(80)  NOT NULL,
  last_name   VARCHAR(80)  NOT NULL,
  PRIMARY KEY (person_id)
) ENGINE=InnoDB;

INSERT INTO persons (person_id, role, first_name, last_name) VALUES
(1, 'student','Іван','Коваль'),
(2, 'student','Марія','Шевченко'),
(3, 'teacher','Олег','Петренко'),
(4,'student','Дмитро','Іваненко'),
(5,'student','Олександр','Гнатюк'),
(6,'student','Наталія','Кравчук'),
(7,'student','Тарас','Лисенко'),
(8,'student','Оксана','Мельник'),
(9,'student','Юрій','Сидоренко'),
(10,'student','Софія','Захарченко'),
(11,'student','Максим','Ковтун'),
(12,'student','Андрій','Савченко'),
(13,'student','Катерина','Романенко'),
(14,'student','Михайло','Бондар'),
(15,'student','Ірина','Левченко'),
(16,'teacher','Світлана','Орлик'),
(17,'teacher','Віталій','Гордієнко'),
(18,'teacher','Ганна','Дорошенко'),
(19,'student','Богдан','Кириленко'),
(20,'student','Лілія','Яковенко'),
(21,'student','Роман','Ткаченко'),
(22,'student','Вікторія','Олійник');


CREATE TABLE sections (
  section_id  INT NOT NULL AUTO_INCREMENT,
  name        VARCHAR(120) NOT NULL,
  description VARCHAR(500) NULL,
  PRIMARY KEY (section_id),
  UNIQUE KEY uq_sections_name (name)
) ENGINE=InnoDB;

INSERT INTO sections (section_id, name, description) VALUES
(1, 'Футбол','Студентська футбольна секція'),
(2, 'Волейбол','Тренування двічі на тиждень'),
(3, 'Легка атлетика','Біг, стрибки, метання'),
(4,'Баскетбол','Командні тренування 5x5'),
(5,'Плавання','Доріжки у басейні корпусу D'),
(6,'Настільний теніс','Розрядні зустрічі щотижня');


CREATE TABLE venues (
  venue_id  INT NOT NULL AUTO_INCREMENT,
  name      VARCHAR(120) NOT NULL,
  location  VARCHAR(200) NOT NULL,
  PRIMARY KEY (venue_id),
  UNIQUE KEY uq_venues_name (name)
) ENGINE=InnoDB;

INSERT INTO venues (venue_id, name, location) VALUES
(1, 'Стадіон №1','Кампус, корпус А, стадіон'),
(2, 'Спортзал В-2','Корпус В, зал 2'),
(3, 'Манеж','Корпус С, манеж'),
(4,'Басейн D','Корпус D, басейн'),
(5,'Зал настільного тенісу','Корпус Е, зал 1');


CREATE TABLE competitions (
  competition_id INT NOT NULL AUTO_INCREMENT,
  title          VARCHAR(200) NOT NULL,
  event_date     DATE NOT NULL,
  venue_id       INT NOT NULL,
  description    VARCHAR(500) NULL,
  PRIMARY KEY (competition_id),
  KEY ix_competitions_date (event_date),
  CONSTRAINT fk_competitions_venue
    FOREIGN KEY (venue_id) REFERENCES venues(venue_id)
    ON UPDATE CASCADE ON DELETE RESTRICT
) ENGINE=InnoDB;

INSERT INTO competitions (competition_id, title, event_date, venue_id, description) VALUES
(1, 'Кубок факультету з футболу','2025-10-15',1,'Відбір та фінал в один день'),
(2, 'Першість з волейболу','2025-11-05',2,'Командний турнір 6x6'),
(3,'Крос легкоатлетичний','2025-10-25',3,'Забіг 3 км'),
(4,'Турнір з баскетболу 3x3','2025-11-20',2,'Швидкий формат 3x3'),
(5,'Кубок з плавання (50м)','2025-12-05',4,'Індивідуальні запливи');


CREATE TABLE section_schedule (
  session_id  INT NOT NULL AUTO_INCREMENT,
  section_id  INT NOT NULL,
  venue_id    INT NOT NULL,
  dow         ENUM('MO','TU','WE','TH','FR','SA','SU') NOT NULL,
  start_time  TIME NOT NULL,
  end_time    TIME NOT NULL,
  PRIMARY KEY (session_id),
  KEY ix_schedule_section (section_id),
  KEY ix_schedule_dow (dow),
  CONSTRAINT fk_schedule_section
    FOREIGN KEY (section_id) REFERENCES sections(section_id)
    ON UPDATE CASCADE ON DELETE CASCADE,
  CONSTRAINT fk_schedule_venue
    FOREIGN KEY (venue_id) REFERENCES venues(venue_id)
    ON UPDATE CASCADE ON DELETE RESTRICT
) ENGINE=InnoDB;

INSERT INTO section_schedule (session_id, section_id, venue_id, dow, start_time, end_time) VALUES
(1, 1, 1, 'MO', '17:00:00', '18:30:00'),
(2, 1, 1, 'WE', '17:00:00', '18:30:00'),
(3, 2, 2, 'TU', '18:00:00', '19:30:00'),
(4, 2, 2, 'TH', '18:00:00', '19:30:00'),
(5, 3, 3, 'FR', '16:00:00', '17:30:00'),
(6, 4, 2, 'TU','19:00:00','20:30:00'),
(7, 4, 2, 'TH','19:00:00','20:30:00'),
(8, 5, 4, 'WE','08:00:00','09:00:00'),
(9, 5, 4, 'FR','08:00:00','09:00:00'),
(10,6, 5, 'MO','15:30:00','17:00:00'),
(11,6, 5, 'WE','15:30:00','17:00:00');


CREATE TABLE section_membership (
  membership_id INT NOT NULL AUTO_INCREMENT,
  person_id     INT NOT NULL,
  section_id    INT NOT NULL,
  status        ENUM('active','inactive') NOT NULL DEFAULT 'active',
  PRIMARY KEY (membership_id),
  KEY ix_membership_person (person_id),
  KEY ix_membership_section (section_id),
  CONSTRAINT fk_membership_person
    FOREIGN KEY (person_id) REFERENCES persons(person_id)
    ON UPDATE CASCADE ON DELETE RESTRICT,
  CONSTRAINT fk_membership_section
    FOREIGN KEY (section_id) REFERENCES sections(section_id)
    ON UPDATE CASCADE ON DELETE RESTRICT
) ENGINE=InnoDB;

INSERT INTO section_membership (membership_id, person_id, section_id, status) VALUES
(1, 1, 1, 'active'),
(2, 2, 2, 'active'),
(3, 3, 1, 'active'),
(4, 4, 1, 'active'),
(5, 5, 1, 'active'),
(6, 6, 2, 'active'),
(7, 7, 2, 'active'),
(8, 8, 3, 'active'),
(9, 9, 3, 'active'),
(10,10,4, 'active'),
(11,11,4, 'active'),
(12,12,5, 'active'),
(13,13,5, 'active'),
(14,14,6, 'active'),
(15,15,6, 'active'),
(16,16,1, 'active'),
(17,17,4, 'active'),
(18,18,5, 'active'),
(19,19,2, 'active'),
(20,20,6, 'active');


CREATE TABLE competition_entries (
  entry_id       INT NOT NULL AUTO_INCREMENT,
  competition_id INT NOT NULL,
  person_id      INT NOT NULL,
  role_in        ENUM('athlete','coach','judge') NOT NULL,
  result_text    VARCHAR(200) NULL,
  PRIMARY KEY (entry_id),
  UNIQUE KEY uq_competition_person_role (competition_id, person_id, role_in),
  KEY ix_entries_competition (competition_id),
  KEY ix_entries_person (person_id),
  CONSTRAINT fk_entries_competition
    FOREIGN KEY (competition_id) REFERENCES competitions(competition_id)
    ON UPDATE CASCADE ON DELETE CASCADE,
  CONSTRAINT fk_entries_person
    FOREIGN KEY (person_id) REFERENCES persons(person_id)
    ON UPDATE CASCADE ON DELETE RESTRICT
) ENGINE=InnoDB;

INSERT INTO competition_entries (entry_id, competition_id, person_id, role_in, result_text) VALUES
(1, 1, 1, 'athlete', NULL),
(2, 1, 2, 'athlete', NULL),
(3, 1, 3, 'judge',  NULL),
(4, 2, 2, 'athlete', NULL),
(5, 2,10, 'athlete', NULL),
(6, 2,11, 'athlete', NULL),
(7, 3, 8, 'athlete', NULL),
(8, 3, 9, 'athlete', NULL),
(9, 3,16, 'judge',  NULL),
(10,4,10, 'athlete', NULL),
(11,4,11, 'athlete', NULL),
(12,4,17, 'judge',  NULL),
(13,5,12, 'athlete', NULL),
(14,5,13, 'athlete', NULL),
(15,5,18, 'judge',  NULL),
(16,1,19, 'athlete', NULL);